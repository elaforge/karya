-- Copyright 2021 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

{-# LANGUAGE OverloadedRecordDot #-}
-- | Standalone driver for tscore.
module Derive.TScore.TScoreMain (main) where
import qualified Control.Monad.Except as Except

import qualified Data.Map as Map
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO
import qualified Data.Tuple as Tuple
import qualified Data.Vector as Vector

import qualified GHC.IO.Encoding as Encoding
import qualified System.Console.GetOpt as GetOpt
import qualified System.Environment as Environment
import qualified System.Exit as Exit
import qualified System.FilePath as FilePath
import qualified System.IO as IO

import qualified Util.Lists as Lists
import qualified Util.Log as Log
import qualified Util.Maps as Maps
import qualified Util.ParseM as ParseM
import qualified Util.Pretty as Pretty

import qualified App.PlayScore as PlayScore
import qualified App.StaticConfig as StaticConfig

import qualified Cmd.Cmd as Cmd
import qualified Cmd.Ky
import qualified Cmd.Simple as Simple

import qualified Derive.DeriveSaved as DeriveSaved
import qualified Derive.LEvent as LEvent
import qualified Derive.Parse.Ky as Ky
import qualified Derive.Score as Score
import qualified Derive.TScore.T as T
import qualified Derive.TScore.TScore as TScore

import qualified Instrument.Inst as Inst
import qualified Local.Config
import qualified Midi.Interface as Interface
import qualified Midi.Midi as Midi

import qualified Perform.Im.Convert as Im.Convert

import qualified Synth.Shared.Note as Shared.Note
import qualified Synth.StreamAudio as StreamAudio
import qualified Ui.Transform as Transform
import qualified Ui.Ui as Ui
import qualified Ui.UiConfig as UiConfig

import           Global
import           Types


-- TODO this compiles Cmd.GlobalKeymap, why?
-- SyncKeycaps -> User.Elaforge.Config -> Local.Config -> DeriveSaved
--
-- So I must either split config into interactive and non-interactive, or have
-- some hack to open keycaps without directly calling SyncKeycaps.

-- * main

main :: IO ()
main = do
    Encoding.setLocaleEncoding Encoding.utf8
    Log.configure $ \state -> state { Log.statePriority = Log.Notice }
    (flags, args, errors) <- GetOpt.getOpt GetOpt.Permute options <$>
        Environment.getArgs
    unless (null errors) $ usage errors
    if  | Check `elem` flags -> mapM_ checkScore args
        | Dump `elem` flags -> mapM_ dumpScore args
        | List `elem` flags -> listDevices
        | otherwise -> case args of
            [fname] -> playScore (Lists.last [d | Device d <- flags]) fname
            _ -> usage []
    where
    usage errors = die $ Text.stripEnd $ Text.unlines $ map txt errors ++
        [ "usage: tscore [ flags ] input.ky"
        , txt $ dropWhile (=='\n') $ GetOpt.usageInfo "" options
        ]

data Flag = Check | Dump | List | Device String
    deriving (Eq, Show)

options :: [GetOpt.OptDescr Flag]
options =
    [ GetOpt.Option [] ["check"] (GetOpt.NoArg Check) "check score only"
    , GetOpt.Option [] ["device"] (GetOpt.ReqArg Device "dev")
        "use named device"
    , GetOpt.Option [] ["dump"] (GetOpt.NoArg Dump) "dump score"
    , GetOpt.Option [] ["list"] (GetOpt.NoArg List) "list output devices"
    ]

die :: Text -> IO a
die msg = do
    Text.IO.hPutStrLn IO.stderr msg
    Exit.exitFailure

checkScore :: FilePath -> IO ()
checkScore fname = do
    cmdConfig <- DeriveSaved.loadCmdConfig
    loadScore fname cmdConfig >>= \case
        Left err -> Text.IO.putStrLn err
        Right (uiState, _) -> Text.IO.putStr $ Transform.showStats uiState

listDevices :: IO ()
listDevices = PlayScore.initialize "tscore" $ \midiInterface -> do
    putStrLn "Audio devices:"
    (devs, defaultDev) <- StreamAudio.getDevices
    forM_ (map fst devs) $ \dev ->
        putStrLn $ (if dev == defaultDev then "* " else "  ") <> show dev
    putStrLn "Midi devices:"
    wdevs <- Interface.writeDevices midiInterface
    staticConfig <- Local.Config.loadStaticConfig
    printMidiDevices wdevs
        (StaticConfig.wdevMap (StaticConfig.midi staticConfig))

dumpScore :: FilePath -> IO ()
dumpScore fname = do
    cmdConfig <- DeriveSaved.loadCmdConfig
    (uiState, cmdState) <- either die pure =<< loadScore fname cmdConfig
    dump <- either (die . pretty) pure $ Ui.eval uiState Simple.dumpState
    Pretty.pprint dump

    blockId <- maybe (die "no root block") pure $
        Ui.config#UiConfig.root #$ uiState
    let (events, logs) = PlayScore.derive uiState cmdState blockId
    mapM_ Log.write logs
    mapM_ (Text.IO.putStrLn . Score.shortEvent) events
    putStrLn "\n\tscore events:"
    mapM_ Log.write logs
    mapM_ (Text.IO.putStrLn . Score.shortEvent) events

    ((imNotes, logs), events) <-
        pure $ convertIm uiState cmdState blockId events
    unless (null imNotes && null logs) $ do
        putStrLn "\n\tim events:"
        mapM_ Log.write logs
        mapM_ Pretty.pprint imNotes

    let ((midiMsgs, scMsgs), logs) =
            DeriveSaved.perform cmdState uiState events
    mapM_ Log.write logs
    unless (null midiMsgs) $ do
        putStrLn "\n\tmidi msgs:"
        mapM_ Pretty.pprint midiMsgs
    unless (null scMsgs) $ do
        putStrLn "\n\tsc msgs:"
        mapM_ Pretty.pprint scMsgs

convertIm :: Ui.State -> Cmd.State -> BlockId
    -> Vector.Vector Score.Event
    -> (([Shared.Note.Note], [Log.Msg]), Vector.Vector Score.Event)
convertIm uiState cmdState blockId events =
    ( LEvent.partition $
        Im.Convert.convert blockId lookupInst $ Vector.toList imEvents
    , restEvents
    )
    where
    (imEvents, restEvents) = Vector.partition isImEvent events
    isImEvent =
        maybe False (isIm . Cmd.instInstrument) . lookupInst
            . Score.eventInstrument
    isIm (Inst.Inst (Inst.Im {}) _) = True
    isIm _ = False
    lookupInst = either (const Nothing) Just
        . Cmd.stateLookupInstrument uiState cmdState

playScore :: Maybe String -> FilePath -> IO ()
playScore mbDevice fname = PlayScore.initialize "tscore" $
        \midiInterface -> do
    cmdConfig <- PlayScore.loadCmdConfig midiInterface
    (uiState, cmdState) <- either die pure =<< loadScore fname cmdConfig
    blockId <- maybe (die "no root block") pure $
        Ui.config#UiConfig.root #$ uiState
    PlayScore.play "tscore" mbDevice midiInterface fname uiState cmdState
        blockId

printMidiDevices :: [(Midi.WriteDevice, [Midi.WriteDevice])]
    -> Map Midi.WriteDevice Midi.WriteDevice -> IO ()
printMidiDevices wdevs wdevMap =
    forM_ wdevs $ \(wdev, aliases) -> Text.IO.putStrLn $ Text.unwords $
        [ "  " <> pretty wdev
        , if null aliases then "" else pretty aliases
        , maybe "" (("<- "<>) . Text.intercalate ", " . map pretty) $
            Map.lookup wdev wdevToNames
        ]
    where wdevToNames = Maps.multimap $ map Tuple.swap $ Map.toList wdevMap

-- * load

type Error = Text

-- | Load a .ky file with a tscore: section.  The ky definitions are compiled
-- into the Cmd.State, and the tscore becomes the Ui.State.
loadScore :: FilePath -> Cmd.Config -> IO (Either Error (Ui.State, Cmd.State))
loadScore fname cmdConfig = Except.runExceptT $ do
    ky <- tryRight . first ParseM.showError =<< liftIO (Ky.loadKy paths fname)
    tscore <- case Ky.kyTscores ky of
        [tscore] -> pure tscore
        [] -> Except.throwError $ txt fname <> ": no tscore: section"
        tscores -> Except.throwError $ txt fname
            <> ": only one tscore: section allowed, got: "
            <> Text.unwords (map (txt . (.tsFile)) tscores)
    let (builtins, aliases, allocs) = Cmd.Ky.compile ky
        cmdState = DeriveSaved.addLibrary builtins aliases $
            Cmd.initialState cmdConfig
    uiState <- tryRight $ first (Cmd.Ky.showTscoreErrors tscore) $ do
        getExtDur <- standaloneDuration cmdState allocs tscore.tsScore
        TScore.scoreToUi getExtDur tscore.tsScore
    pure (Ui.config#UiConfig.allocations #= allocs $ uiState, cmdState)
    where
    -- Imports are relative to the file, then the usual ky paths.
    paths = FilePath.takeDirectory fname : Cmd.configKyPaths cmdConfig

-- * tscore

{- | Standalone tscore has no Ui.State, since it's in the middle of creating
    it, so make it from the score itself.

    The calls whose durations I want are usually transformers on a tscore
    block, e.g. @repeat=2 | b@, and the deriver can only call @b@ if it's
    actually in the Ui.State.  So do a first pass with 'noExternalDuration',
    which resolves everything tscore can do by itself.  That's exactly the
    blocks the external calls want to call, and the tracks that fail are the
    ones I'm about to resolve here.  It means parsing and resolving the score
    twice, but that's cheap next to deriving.
-}
standaloneDuration :: Cmd.State -> UiConfig.Allocations -> T.Score
    -> Either [T.Error] TScore.GetExternalCallDuration
standaloneDuration cmdState allocs tscore = do
    (_errs, blocks) <- TScore.trackBlocks_ namespace TScore.noExternalDuration
        tscore
    uiState <- first (pure . T.Error Nothing . pretty) $ Ui.exec Ui.empty $ do
        mapM_ TScore.uiBlock blocks
        Ui.modifyConfig $ UiConfig.allocations #= allocs
    pure $ TScore.getExternalDuration uiState cmdState
    where namespace = UiConfig.configNamespace UiConfig.emptyConfig
