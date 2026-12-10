-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

-- | Standalone driver for jscore.
module Derive.JScore.JScoreMain (main) where
import qualified Data.List as List
import qualified Data.Map as Map
import qualified Data.Maybe as Maybe
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO

import qualified GHC.IO.Encoding as Encoding
import qualified System.Console.GetOpt as GetOpt
import qualified System.Environment as Environment
import qualified System.Exit as Exit

import qualified Util.Lists as Lists
import qualified Util.Pretty as Pretty
import qualified Util.Texts as Texts

import qualified Cmd.Simple as Simple
import qualified Derive.JScore.Check as Check
import qualified Derive.JScore.Format as Format
import qualified Derive.JScore.JScore as JScore
import qualified Derive.JScore.Parse as Parse
import qualified Derive.JScore.T as T

import qualified Ui.ScoreTime as ScoreTime
import qualified Ui.Ui as Ui

import           Global
import           Types


main :: IO ()
main = do
    Encoding.setLocaleEncoding Encoding.utf8
    (flags, args, errors) <- GetOpt.getOpt GetOpt.Permute options <$>
        Environment.getArgs
    unless (null errors) $ usage errors
    when (null args) $ usage []
    transform <- maybe (pure id) parseTransform $
        Lists.last [t | Transform t <- flags]
    filterInst <- traverse (parseInstrument . txt) $
        Lists.last [i | Instrument i <- flags]
    ok <- if
        | Check `elem` flags -> and <$> mapM checkScore args
        | Format `elem` flags ->
            and <$> mapM (formatScore filterInst transform) args
        | Dump `elem` flags ->
            and <$> mapM (dumpScore filterInst (Pretty `elem` flags)) args
        | otherwise -> usage []
    unless ok Exit.exitFailure
    where
    usage errors = die $ Text.stripEnd $ Text.unlines $ map txt errors ++
        [ "usage: jscore [ --check | --format | --dump ] input.jscore ..."
        , txt $ dropWhile (=='\n') $ GetOpt.usageInfo "" options
        ]

data Flag = Check | Format | Dump | Transform String | Pretty
    | Instrument String
    deriving (Eq, Show)

options :: [GetOpt.OptDescr Flag]
options =
    [ GetOpt.Option [] ["check"] (GetOpt.NoArg Check)
        "parse and check, print errors"
    , GetOpt.Option [] ["format"] (GetOpt.NoArg Format)
        "reprint in normalized form"
    , GetOpt.Option [] ["dump"] (GetOpt.NoArg Dump)
        "integrate and dump the resulting blocks"
    , GetOpt.Option [] ["transform"] (GetOpt.ReqArg Transform "from:to")
        "with --format, convert laras, e.g. pelog-lima:pelog-barang"
    , GetOpt.Option [] ["pretty"] (GetOpt.NoArg Pretty)
        "pretty print output"
    , GetOpt.Option [] ["instrument"] (GetOpt.ReqArg Instrument "inst")
        "with --format or --dump, only include this instrument, e.g. gambang"
    ]

die :: Text -> IO a
die = Exit.die . untxt

parseTransform :: String -> IO Check.Transform
parseTransform arg = case Text.splitOn ":" (txt arg) of
    [from, to] -> do
        from <- laras from
        to <- laras to
        maybe (die $ "no conversion from " <> Parse.larasEnum from <> " to "
                <> Parse.larasEnum to)
            pure (Check.convertLaras from to)
    _ -> die $ "expected from:to, got: " <> txt arg
    where
    laras name = maybe (die $ "unknown laras: " <> name <> ", expected one of: "
            <> Text.unwords (map Parse.larasEnum [minBound ..]))
        pure $ lookup name [(Parse.larasEnum l, l) | l <- [minBound ..]]

parseInstrument :: Text -> IO T.Instrument
parseInstrument arg = maybe (die err) pure $ Map.lookup arg instruments
    where
    instruments = Map.fromList $ Lists.keyOn Parse.instrumentEnum [minBound ..]
    err = "unknown instrument: " <> arg <> ", expected one of: "
        <> Text.unwords (map Parse.instrumentEnum [minBound ..])

-- | Parse and check, and print errors.  Return False if there were any.
checkScore :: FilePath -> IO Bool
checkScore fname = do
    source <- Text.IO.readFile fname
    let errs = either id (const []) (JScore.convertSource fname source)
    mapM_ Text.IO.putStrLn errs
    pure $ null errs

formatScore :: Maybe T.Instrument -> Check.Transform -> FilePath -> IO Bool
formatScore mbInst transform fname = do
    source <- Text.IO.readFile fname
    case withInst <$> Parse.parseScore source of
        Left err -> onError $ txt fname <> ": " <> err
        Right score -> do
            let (lines, errs) = Format.formatScore transform score
            mapM_ Text.IO.putStrLn lines
            unless (null errs) $ putStrLn ""
            mapM_ (Text.IO.putStrLn . T.showError fname source) errs
            pure $ null errs
    where withInst = maybe id Check.filterInstrument mbInst

-- | Integrate into an empty Ui.State, and print the blocks it creates.
dumpScore :: Maybe T.Instrument -> Bool -> FilePath -> IO Bool
dumpScore mbInst prettyScore fname = do
    source <- Text.IO.readFile fname
    let unerror = either (Left . pretty) (either (Left . Text.unlines) Right)
    result <- pure $ unerror $ Ui.eval Ui.empty $
        case withInst <$> Parse.parseScore source of
            Left err -> pure $ Left [txt fname <> ": " <> err]
            Right score -> JScore.integrateScore fname source score >>= \case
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
    withInst = maybe id Check.filterInstrument mbInst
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

onError :: Text -> IO Bool
onError msg = Text.IO.putStrLn msg >> pure False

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
