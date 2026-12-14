-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

-- | Standalone driver for jscore.
module Derive.JScore.JScoreMain (main) where
import qualified Data.Either as Either
import qualified Data.List as List
import qualified Data.Map as Map
import qualified Data.Maybe as Maybe
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO

import qualified GHC.IO.Encoding as Encoding
import qualified System.Console.GetOpt as GetOpt
import qualified System.Environment as Environment
import qualified System.Exit as Exit
import qualified System.IO as IO

import qualified Util.Lists as Lists
import qualified Util.ParseM as ParseM
import qualified Util.Pretty as Pretty
import qualified Util.Texts as Texts

import qualified App.PlayScore as PlayScore
import qualified Cmd.Cmd as Cmd
import qualified Cmd.Ky
import qualified Cmd.Simple as Simple
import qualified Derive.DeriveSaved as DeriveSaved
import qualified Derive.JScore.Check as Check
import qualified Derive.JScore.Db as Db
import qualified Derive.JScore.Format as Format
import qualified Derive.JScore.JScore as JScore
import qualified Derive.JScore.Parse as Parse
import qualified Derive.JScore.T as T
import qualified Derive.Parse.Ky as Ky

import qualified Ui.ScoreTime as ScoreTime
import qualified Ui.Ui as Ui
import qualified Ui.UiConfig as UiConfig

import           Global
import           Types


main :: IO ()
main = do
    Encoding.setLocaleEncoding Encoding.utf8
    (flags, args, errors) <- GetOpt.getOpt GetOpt.Permute options <$>
        Environment.getArgs
    unless (null errors) $ usage errors
    toLaras <- traverse parseLaras $ Lists.last [t | Transform t <- flags]
    filterInst <- traverse (parsePart . txt) $
        Lists.last [i | Instrument i <- flags]
    ok <- case args of
        [] -> usage []
        "check" : scores -> and <$> mapM checkScore scores
        "format" : scores ->
            and <$> mapM (formatScore filterInst toLaras) scores
        "dump" : scores -> and <$>
            mapM (dumpScore filterInst toLaras (Pretty `elem` flags)) scores
        "db" : scores -> searchDb scores
        ["play", score] -> playScore filterInst toLaras
            (Lists.last [d | Device d <- flags]) score
        "play" : _ -> usage ["play takes one score"]
        cmd : _ -> usage ["unknown cmd: " <> cmd]
    unless ok Exit.exitFailure
    where
    usage errors = die $ Text.stripEnd $ Text.unlines $ map txt errors ++
        [ "usage: jscore [ check | format | dump | db ] input.jscore ..."
        , "       jscore play input.jscore"
        , txt $ dropWhile (=='\n') $ GetOpt.usageInfo "" options
        ]

data Flag = Transform String | Pretty | Instrument String | Device String
    deriving (Eq, Show)

options :: [GetOpt.OptDescr Flag]
options =
    [ GetOpt.Option [] ["transform"] (GetOpt.ReqArg Transform "laras")
        "convert all parts to this laras"
    , GetOpt.Option [] ["pretty"] (GetOpt.NoArg Pretty)
        "pretty print output"
    , GetOpt.Option [] ["instrument"] (GetOpt.ReqArg Instrument "inst")
        "only include this instrument, e.g. gambang, or balungan for only\
        \ the balungan"
    , GetOpt.Option [] ["device"] (GetOpt.ReqArg Device "dev")
        "play on this audio device"
    ]

die :: Text -> IO a
die = Exit.die . untxt

parseLaras :: String -> IO T.Laras
parseLaras arg = maybe (die err) pure $
    lookup (txt arg) [(T.larasEnum l, l) | l <- [minBound ..]]
    where
    err = "unknown laras: " <> txt arg <> ", expected one of: "
        <> Text.unwords (map T.larasEnum [minBound ..])

parsePart :: Text -> IO Check.Part
parsePart arg = maybe (die err) pure $ Map.lookup arg parts
    where
    parts = Map.fromList $ ("balungan", Check.PartBalungan)
        : [ (T.instrumentEnum inst, Check.PartInstrument inst)
          | inst <- [minBound ..]
          ]
    err = "unknown instrument: " <> arg <> ", expected one of: "
        <> Text.unwords (Map.keys parts)

-- * play

-- | Integrate the score, and derive and play it with 'defaultKy'.
playScore :: Maybe Check.Part -> Maybe T.Laras -> Maybe String -> FilePath
    -> IO Bool
playScore mbInst toLaras mbDevice fname =
        PlayScore.initialize "jscore" $ \midiInterface -> do
    cmdConfig <- PlayScore.loadCmdConfig midiInterface
    ky <- either (die . ParseM.showError) pure
        =<< Ky.loadKyCode (Cmd.configKyPaths cmdConfig) defaultKy
    let (builtins, aliases, allocs) = Cmd.Ky.compile ky
        cmdState = DeriveSaved.addLibrary builtins aliases $
            Cmd.initialState cmdConfig
    source <- Text.IO.readFile fname
    score <- either (die . ((txt fname <> ": ") <>)) pure $
        maybe id Check.filterPart mbInst <$> Parse.parseScore source
    uiState <- either (die . pretty) pure $ Ui.exec Ui.empty $
        JScore.integrateScore toLaras fname source score >>= \case
            Left errs -> Ui.throw $ Text.unlines errs
            Right (Nothing, _) -> Ui.throw "no toplevel block"
            Right (Just blockId, _) -> Ui.setRootId blockId
    uiState <- pure $ Ui.config#UiConfig.allocations #= allocs $ uiState
    blockId <- maybe (die "no root block") pure $
        Ui.config#UiConfig.root #$ uiState
    PlayScore.play "jscore" mbDevice midiInterface fname uiState cmdState
        blockId
    pure True

defaultKy :: Ky.Code
defaultKy =
    "note transformer:\n\
    \GLOBAL = scale = pelog-lima | dyn = .75\n\
    \instrument:\n\
    \>gam pianoteq/                   [ms] loop1 1..16\n\
    \>gb sampler/gender-panerus       [ms] im { env: { pan: -.2 } }\n\
    \>gp sampler/wayang-kantilan-isep [ms] im\n\
    \>si sampler/zheng                [ms] im { env: { pan: -.4, dyn: .7 } }\n\
    \>balungan sampler/slenthem       [ms] im\n\
    \>gong sampler/sc-gong            [ms] im\n\
    \>kenong sampler/kenong           [ms] im\n"

-- * check

-- | Parse and check, and print errors.  Return False if there were any.
checkScore :: FilePath -> IO Bool
checkScore fname = do
    source <- Text.IO.readFile fname
    let errs = either id (const []) (JScore.convertSource fname source)
    mapM_ Text.IO.putStrLn errs
    pure $ null errs

-- * format

formatScore :: Maybe Check.Part -> Maybe T.Laras -> FilePath -> IO Bool
formatScore mbInst toLaras fname = do
    source <- Text.IO.readFile fname
    case withInst <$> Parse.parseScore source of
        Left err -> onError $ txt fname <> ": " <> err
        Right score -> do
            let (lines, errs) = Format.formatScore toLaras score
            mapM_ Text.IO.putStrLn lines
            unless (null errs) $ putErrLn ""
            mapM_ (putErrLn . T.showError fname source) errs
            pure $ null errs
    where withInst = maybe id Check.filterPart mbInst

-- * dump

-- | Integrate into an empty Ui.State, and print the blocks it creates.
dumpScore :: Maybe Check.Part -> Maybe T.Laras -> Bool -> FilePath
    -> IO Bool
dumpScore mbInst toLaras prettyScore fname = do
    source <- Text.IO.readFile fname
    let unerror = either (Left . pretty) (either (Left . Text.unlines) Right)
    result <- pure $ unerror $ Ui.eval Ui.empty $
        case withInst <$> Parse.parseScore source of
            Left err -> pure $ Left [txt fname <> ": " <> err]
            Right score ->
                JScore.integrateScore toLaras fname source score >>= \case
                Left errs -> pure $ Left errs
                Right _ -> Right <$> Simple.dumpState
    case result of
        Left err -> onError err
        Right (_, _, blocks) -> do
            blocks <- pure $ map simplify blocks
            if prettyScore
                then mapM_ Text.IO.putStrLn $ List.intercalate [""]
                    [ Simple.formatBlocks 16
                        (inferStepDur (map snd (snd block)))
                        [block]
                    | block <- blocks
                    ]
                else Pretty.pprint blocks
            pure True
    where
    withInst = maybe id Check.filterPart mbInst
    simplify (idName, title, tracks, _skeleton) =
        ( Texts.unwords2 idName (Text.strip $ Text.takeWhile (/='|') title)
        , map simplifyTrack $ Maybe.catMaybes tracks
        )
    simplifyTrack (_, title, events) =
        ( Text.strip $ Text.takeWhile (/='|') title
        , map simplifyEvent events
        )
    -- TODO back to Simple.EventT
    simplifyEvent (s, d, t) =
        (ScoreTime.fromDouble s, ScoreTime.fromDouble d, t)

-- | Cell duration for a block: the smallest gap between event starts.  This
-- assumes the starts are on a regular grid, which is true for integrated
-- jscore, otherwise some events won't be shown.
inferStepDur :: [[(TrackTime, a, b)]] -> TrackTime
inferStepDur tracks =
    fromMaybe 1 $ Lists.minimum $ filter (>0.001) $
        zipWith (-) (drop 1 starts) starts
    where
    starts = Lists.unique $ List.sort $
        0 : [start | events <- tracks, (start, _, _) <- events]

-- * db

searchDb :: [FilePath] -> IO Bool
searchDb fnames = do
    (errors, entries) <- fmap concat . Either.partitionEithers <$>
        mapM Db.load fnames
    Db.printEntries entries
    when (not (null errors)) $ do
        putErrLn ""
        mapM_ putErrLn errors
    pure $ not (null errors)

-- * util

onError :: Text -> IO Bool
onError msg = putErrLn msg >> pure False

putErrLn :: Text -> IO ()
putErrLn = Text.IO.hPutStrLn IO.stderr
