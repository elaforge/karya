-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

-- | Standalone driver for jscore.
module Derive.JScore.JScoreMain (main) where
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO
import qualified GHC.IO.Encoding as Encoding
import qualified System.Console.GetOpt as GetOpt
import qualified System.Environment as Environment
import qualified System.Exit as Exit
import qualified System.IO as IO

import qualified Util.Lists as Lists
import qualified Util.Logger as Logger
import qualified Util.Pretty as Pretty

import qualified Cmd.Simple as Simple
import qualified Derive.JScore.Check as Check
import qualified Derive.JScore.Format as Format
import qualified Derive.JScore.JScore as JScore
import qualified Derive.JScore.Parse as Parse
import qualified Derive.JScore.T as T

import qualified Ui.Ui as Ui

import           Global


main :: IO ()
main = do
    Encoding.setLocaleEncoding Encoding.utf8
    (flags, args, errors) <- GetOpt.getOpt GetOpt.Permute options <$>
        Environment.getArgs
    unless (null errors) $ usage errors
    when (null args) $ usage []
    transform <- maybe (pure id) parseTransform $
        Lists.last [t | Transform t <- flags]
    ok <- if
        | Check `elem` flags -> and <$> mapM checkScore args
        | Format `elem` flags -> and <$> mapM (formatScore transform) args
        | Dump `elem` flags -> and <$> mapM dumpScore args
        | otherwise -> usage []
    unless ok Exit.exitFailure
    where
    usage errors = die $ Text.stripEnd $ Text.unlines $ map txt errors ++
        [ "usage: jscore [ --check | --format | --dump ] input.jscore ..."
        , txt $ dropWhile (=='\n') $ GetOpt.usageInfo "" options
        ]

data Flag = Check | Format | Dump | Transform String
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
    ]

die :: Text -> IO a
die msg = do
    Text.IO.hPutStrLn IO.stderr msg
    Exit.exitFailure

-- | Parse e.g. pelog-lima->pelog-barang.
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

-- | Parse and check, and print errors.  Return False if there were any.
checkScore :: FilePath -> IO Bool
checkScore fname = do
    source <- Text.IO.readFile fname
    case Parse.parseScore source of
        Left err -> Text.IO.putStrLn err >> pure False
        Right score -> do
            let errs = snd $ Logger.runId $ Check.forFormat score
            mapM_ (Text.IO.putStrLn . T.showError fname source) errs
            pure $ null errs

formatScore :: Check.Transform -> FilePath -> IO Bool
formatScore transform fname = do
    source <- Text.IO.readFile fname
    case Parse.parseScore source of
        Left err -> Text.IO.putStrLn err >> pure False
        Right score -> do
            let (lines, errs) = Format.formatScore transform score
            mapM_ Text.IO.putStrLn lines
            unless (null errs) $ putStrLn ""
            mapM_ (Text.IO.putStrLn . T.showError fname source) errs
            pure $ null errs

-- | Integrate into an empty Ui.State, and dump the blocks it creates.
dumpScore :: FilePath -> IO Bool
dumpScore fname = do
    source <- Text.IO.readFile fname
    case Ui.runId Ui.empty (JScore.integrate fname source) of
        Left err -> Text.IO.putStrLn (pretty err) >> pure False
        Right (Left errs, _, _) -> mapM_ Text.IO.putStrLn errs >> pure False
        Right (Right _, uiState, _) -> case Ui.eval uiState Simple.dumpState of
            Left err -> Text.IO.putStrLn (pretty err) >> pure False
            Right dump -> Pretty.pprint dump >> pure True

-- TODO better dump format?

-- -- | Show results of integration from ghci.
-- _printIntegrate :: FilePath -> IO ()
-- _printIntegrate fname = do
--     source <- Text.IO.readFile fname
--     case convertSource fname source of
--         Left errors -> mapM_ Text.IO.putStrLn errors
--         Right (toplevel, blocks) -> do
--             mapM_ Text.IO.putStrLn $ List.intercalate [""] $ map ppBlock blocks
--             mapM_ Text.IO.putStrLn $ ppBlock toplevel
--     where
--     ppBlock (ConvertedBlock name tracks _) =
--         name <> ":" : concatMap ppTracks tracks
--     ppTracks (note, controls) = ppTrack note : map ppTrack controls
--     ppTrack (Convert.Track title events) = title <> ": "
--         <> Text.unwords (map ppEvent events)
--     ppEvent e = pretty (Event.start e)
--         <> (if Event.duration e == 0 then "" else "~" <> pretty (Event.end e))
--         <> (if Event.text e == "" then "" else "(" <> Event.text e <> ")")
