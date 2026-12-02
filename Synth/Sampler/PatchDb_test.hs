-- Copyright 2021 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

module Synth.Sampler.PatchDb_test where
import qualified Data.Algorithm.Diff as Diff
import qualified Data.List as List
import qualified Data.Map as Map
import qualified Data.Set as Set

import qualified System.Directory as Directory
import qualified System.FilePath as FilePath
import           System.FilePath ((</>))

import qualified Util.Files as Files
import qualified Util.Lists as Lists
import qualified Cmd.Cmd as Cmd
import qualified Cmd.CmdTest as CmdTest
import qualified Cmd.Instrument.ImInst as ImInst
import qualified Cmd.MidiThru as MidiThru
import qualified Cmd.Msg as Msg
import qualified Cmd.PhysicalKey as PhysicalKey

import qualified Derive.C.Bali.Gangsa as Gangsa
import qualified Derive.DeriveTest as DeriveTest
import qualified Derive.ScoreT as ScoreT
import qualified Instrument.Common as Common
import qualified Synth.Sampler.Patch as Patch
import qualified Synth.Sampler.Patch.KendangBali as KendangBali
import qualified Synth.Sampler.PatchDb as PatchDb
import qualified Synth.Shared.Note as Note
import qualified Synth.Shared.Thru as Thru
import qualified Ui.Ui as Ui
import qualified Ui.UiConfig as UiConfig

import           Global
import           Util.Test


diffContents :: Bool
diffContents = False

test_kendang_pasang_thru :: Test
test_kendang_pasang_thru = do
    -- The pasang dummy dispatches to wadon and lanang, and each uses its own
    -- thru.  'y' is +Ø, which plays both.
    result <- runThru (KendangBali.allocations "k") ">k" $ do
        resolved <- Cmd.getInstrument "k"
        handler <- Cmd.require "no cmd" $ Lists.head $ Cmd.instCmds $
            Common.commonCode $ Cmd.instCommon resolved
        Cmd.call handler (CmdTest.keyDown (PhysicalKey.physicalKey 'y'))
    equal (CmdTest.resultVal result) (Right (Just Cmd.Done))
    -- Both are in one message, since play_cache stops the previous notes on
    -- each message.
    equal (eSampleDirs result)
        [["kendang-bali/legong/lanang", "kendang-bali/legong/wadon"]]

test_wayang_pasang_thru :: Test
test_wayang_pasang_thru = do
    let allocs = ImInst.imAllocations
            [ ("p", "sampler/wayang-pemade-umbang", id)
            , ("s", "sampler/wayang-pemade-isep", id)
            ]
            <> ImInst.dummyAllocations
            [ ("w", "sampler/wayang-pemade"
              , Common.addCenviron Gangsa.instPolos (ScoreT.Instrument "p")
                . Common.addCenviron Gangsa.instSangsih
                    (ScoreT.Instrument "s")
              )
            ]
        run = runThru allocs ">w" . mapM_ (MidiThru.cmdThru . Msg.InputNote)
    -- The dummy's thru-transformer realizes to polos and sangsih, and the
    -- NoteOff goes to both.
    result <- run
        [CmdTest.noteOn 1 (CmdTest.pitch 4 0 0), CmdTest.noteOff 1]
    equal (CmdTest.resultVal result) (Right (Just ()))
    equal (eSampleDirs result)
        [["wayang/pemade/umbang", "wayang/pemade/isep"]]
    equal (length [() | Cmd.ImThru Thru.Stop <- CmdTest.resultThru result]) 2

test_im_thru :: Test
test_im_thru = do
    let allocs = ImInst.imAllocations [("s", "sampler/wayang-pemade-isep", id)]
        run = runThru allocs ">s" . mapM_ (MidiThru.cmdThru . Msg.InputNote)
    result <- run [CmdTest.noteOn 1 (CmdTest.pitch 4 0 0), CmdTest.noteOff 1]
    equal (CmdTest.resultVal result) (Right (Just ()))
    equal (eSampleDirs result) [["wayang/pemade/isep"]]
    equal (length [() | Cmd.ImThru Thru.Stop <- CmdTest.resultThru result]) 1

runThru :: UiConfig.Allocations -> Text -> Cmd.CmdId a
    -> IO (CmdTest.Result a)
runThru allocs title cmd = do
    let ustate = (Ui.config#UiConfig.allocations #= allocs) $
            CmdTest.makeTracks [(title, [])]
        cstate = (CmdTest.mkCmdState (DeriveTest.synthsToDb [PatchDb.synth]))
            { Cmd.stateEdit = CmdTest.defaultEditState
                { Cmd.stateKbdEntry = True }
            }
    cstate <- CmdTest.updatePerformance Ui.empty ustate cstate mempty
    pure $ CmdTest.run ustate cstate $ CmdTest.setSel 1 0 1 0 >> cmd

-- | The patch directories of the samples played, for each thru message.
eSampleDirs :: CmdTest.Result a -> [[FilePath]]
eSampleDirs result =
    [ map dir plays
    | Cmd.ImThru (Thru.Plays plays) <- CmdTest.resultThru result
    ]
    where
    dir = FilePath.joinPath . take 3 . FilePath.splitDirectories
        . FilePath.makeRelative (Patch._rootDir PatchDb.db) . Thru._sample

test_samples_exist :: Test
test_samples_exist = do
    let root = Patch._rootDir PatchDb.db
    -- Avoid spamming a zillion errors if we just don't have samples here.
    -- CI doesn't check have the samples, so it doesn't check this.
    -- TODO: omit this specific test for CI
    ifM (not <$> Directory.doesDirectoryExist root)
        (putStrLn $ "=== no sample root directory: " <> root) $ do
    forM_ allFilenames $ \(name, dir, fnames) -> unless (exclude name) $ do
        ifM (not <$> Directory.doesDirectoryExist (root </> dir))
            (putStrLn $ "=== no sample directory: " <> root </> dir) $ do
        notEqual (length fnames) 0
        forM_ fnames $ \fname ->
            unlessM (Directory.doesFileExist (root </> fname)) $
                failure $ name <> ": " <> txt fname
        when diffContents $
            diffDirContents name dir fnames
    where
    -- This one lets you directly pick samples at "runtime".
    exclude = (=="sample")

-- | If the sample coverage doesn't match, it's easier to debug with a diff.
diffDirContents :: Text -> FilePath -> [FilePath] -> IO ()
diffDirContents name dir fnames = do
    exist <- filter isSample . map (drop (length root + 1)) <$>
        Files.listRecursive (const True) (root </> dir)
    let (extra, notFound) = diff (List.sort exist) fnames
    unless (null notFound) $
        failure $ name <> " references samples that don't exist:\n"
            <> txt (unlines notFound)
    unless (null extra) $
        failure $ name <> " has samples that it doesn't reference:\n"
            <> txt (unlines extra)
    where
    root = Patch._rootDir PatchDb.db
    isSample fname = any (`List.isSuffixOf` fname) [".flac", ".wav"]

diff :: Eq a => [a] -> [a] -> ([a], [a])
diff xs ys = ([x | Diff.First x <- diffs], [x | Diff.Second x <- diffs])
    where diffs = Diff.getDiff xs ys

allFilenames :: [(Note.PatchName, FilePath, [FilePath])]
allFilenames = mapMaybe extract $ Map.toAscList $ Patch._patches PatchDb.db
    where
    extract (name, patch) = case ImInst.patchDummy (Patch._karyaPatch patch) of
        Just _ -> Nothing
        Nothing -> Just
            ( name
            , Patch._dir patch
            , map (Patch._dir patch </>)
                (Set.toList (Patch._allFilenames patch))
            )
