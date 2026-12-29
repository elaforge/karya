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
import qualified Derive.JScore.Db as Db
import qualified Derive.JScore.Format as Format
import qualified Derive.JScore.JScore as JScore
import qualified Derive.JScore.Parse as Parse
import qualified Derive.JScore.T as T
import qualified Derive.JScore.Toplevel as Toplevel
import qualified Derive.JScore.Transform as Transform
import qualified Derive.Parse.Ky as Ky
import qualified Derive.ShowVal as ShowVal

import qualified Ui.ScoreTime as ScoreTime
import qualified Ui.Ui as Ui
import qualified Ui.UiConfig as UiConfig

import           Global
import           Types


type Error = Text

main :: IO ()
main = do
    Encoding.setLocaleEncoding Encoding.utf8
    (flags, args, errors) <- GetOpt.getOpt GetOpt.Permute options <$>
        Environment.getArgs
    unless (null errors) $ usage errors
    config <- either die pure $ parseConfig flags
    let tags = Map.fromList $ map parseTag $ concat [ts | Tags ts <- flags]
    ok <- case args of
        [] -> usage []
        "check" : scores -> and <$> mapM (checkScore config) scores
        "format" : scores -> and <$> mapM (formatScore config) scores
        "dump" : scores -> and <$> mapM (dumpScore config fmt) scores
            where
            fmt | FormatHorizontal `elem` flags = FormatH
                | FormatVertical `elem` flags = FormatV
                | otherwise = FormatRaw
        "db" : scores -> searchDb DbSearch config tags scores
        "db-diff" : scores -> searchDb DbDiff config tags scores
        "db-dump" : scores -> searchDb DbDump config tags scores
        ["play", score] -> playScore
            (fromMaybe 1 (Lists.last [t | Tempo t <- flags]))
            config
            (Lists.last [d | Device d <- flags])
            score
        "play" : _ -> usage ["play takes one score"]
        cmd : _ -> usage ["unknown cmd: " <> cmd]
    unless ok Exit.exitFailure
    where
    usage errors = die $ Text.stripEnd $ Text.unlines $ map txt errors ++
        [ "usage: jscore [ check | format | dump | db ] input.jscore ..."
        , "       jscore play input.jscore"
        , txt $ dropWhile (=='\n') $ GetOpt.usageInfo "" options
        ]
    parseTag w = (pre, Text.drop 1 post)
        where (pre, post) = Text.break (=='=') w

data Flag
    = Device String
    | Instrument String
    | Section String
    | Tags [Text]
    | Tempo Double
    | Transform String
    | FormatHorizontal
    | FormatVertical
    deriving (Eq, Show)

options :: [GetOpt.OptDescr Flag]
options =
    [ GetOpt.Option [] ["device"] (GetOpt.ReqArg Device "dev")
        "play on this audio device"
    , GetOpt.Option [] ["instrument"] (GetOpt.ReqArg Instrument "inst,...")
        "only include these instruments, e.g. gambang,gender-barung, or\
        \ balungan, gong, kenong"
    , GetOpt.Option [] ["section"] (GetOpt.ReqArg Section "section[,irama]")
        "start at this section, e.g. ompak, or ompak,dadi for ompak in irama\
        \ dadi"
    , GetOpt.Option [] ["tags"]
        (GetOpt.ReqArg (Tags . Text.splitOn "," . txt) "a=b,c=d")
        "search tags for db"
    , GetOpt.Option [] ["tempo"] (GetOpt.ReqArg (Tempo . read) "n")
        "set tempo"
    , GetOpt.Option [] ["laras"] (GetOpt.ReqArg Transform "laras")
        "convert all parts to this laras"
    , GetOpt.Option [] ["horizontal"] (GetOpt.NoArg FormatHorizontal)
        "pretty print output"
    , GetOpt.Option [] ["vertical"] (GetOpt.NoArg FormatVertical)
        "pretty print output"
    ]

die :: Text -> IO a
die = Exit.die . untxt

-- * Config

data Config = Config
    { configSection :: Maybe T.Section
    , configIrama :: Maybe T.Irama
    , configInstrument :: Instruments
    , configLaras :: Maybe T.Laras
    } deriving (Show, Eq)

integrateConfig :: Config -> JScore.Config
integrateConfig config = JScore.defaultConfig
    { JScore.configLaras = config.configLaras
    , JScore.configToplevelInstruments =
        if null toplevelInsts then JScore.toplevelInstruments
            else toplevelInsts
    , JScore.configInstruments = if null insts then [minBound ..] else insts
    }
    where
    (insts, toplevelInsts) = config.configInstrument

type Instruments = ([T.Instrument], [Toplevel.Instrument])

parseConfig :: [Flag] -> Either Error Config
parseConfig flags = do
    configLaras <- traverse parseLaras $ Lists.last [t | Transform t <- flags]
    (configSection, configIrama) <- maybe
        (Right (Nothing, Nothing)) parseSection $
        Lists.last [txt s | Section s <- flags]
    (insts, topInsts) <- unzip <$>
        mapM parseInstrument [txt i | Instrument i <- flags]
    let configInstrument = (concat insts, concat topInsts)
    pure $ Config { configSection, configIrama, configInstrument, configLaras }

parseLaras :: String -> Either Error T.Laras
parseLaras = T.parseEnum T.larasEnum . txt

parseSection :: Text -> Either Error (Maybe T.Section, Maybe T.Irama)
parseSection arg = case Text.splitOn "," arg of
    [section] -> Right (Just section, Nothing)
    [section, irama] -> do
        irama <- T.parseIrama irama
        pure (Just section, Just irama)
    _ -> Left $ "expected section or section,irama: " <> arg

withSection :: Config -> T.Score a -> T.Score a
withSection config = case config.configSection of
    Nothing -> id
    Just section -> Transform.dropUntilSection section config.configIrama

parseInstrument :: Text -> Either Error Instruments
parseInstrument arg =
    Either.partitionEithers <$> mapM parse (Text.splitOn "," arg)
    where
    parse name = maybe (Left (err name)) Right $ Map.lookup name names
    names = Map.fromList $ concat
        [ [(T.instrumentEnum inst, Left inst) | inst <- [minBound ..]]
        , [ (Toplevel.instrumentName inst, Right inst)
          | inst <- JScore.toplevelInstruments
          ]
        ]
    err name = "unknown instrument: " <> name <> ", expected one of: "
        <> Text.unwords (Map.keys names)

-- * play

-- | Integrate the score, and derive and play it.
playScore :: Double -> Config -> Maybe String -> FilePath -> IO Bool
playScore tempo config mbDevice fname =
        PlayScore.initialize "jscore" $ \midiInterface -> do
    cmdConfig <- PlayScore.loadCmdConfig midiInterface
    ky <- either (die . ParseM.showError) pure
        =<< Ky.loadKyCode (Cmd.configKyPaths cmdConfig) (defaultKy tempo)
    let (builtins, aliases, allocs) = Cmd.Ky.compile ky
        cmdState = DeriveSaved.addLibrary builtins aliases $
            Cmd.initialState cmdConfig
    source <- Text.IO.readFile fname
    score <- either (die . ((txt fname <> ": ") <>)) pure $
        withSection config <$> Parse.parseScore source
    uiState <- either (die . pretty) pure $ Ui.exec Ui.empty $ do
        result <- JScore.integrateScore (integrateConfig config) fname source
            score
        val <- Ui.requireRight Text.unlines result
        case val of
            (Nothing, _) -> Ui.throw "no toplevel block"
            (Just blockId, _) -> Ui.setRootId blockId
    uiState <- pure $ Ui.config#UiConfig.allocations #= allocs $ uiState
    blockId <- maybe (die "no root block") pure $
        Ui.config#UiConfig.root #$ uiState
    PlayScore.play "jscore" mbDevice midiInterface fname uiState cmdState
        blockId
    pure True

defaultKy :: Double -> Ky.Code
defaultKy tempo =
    "note transformer:\n\
    \GLOBAL = scale = pelog-lima | dyn = .75\n\
    \    | tempo = " <> ShowVal.showVal tempo <> "\n\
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
checkScore :: Config -> FilePath -> IO Bool
checkScore config fname = do
    source <- Text.IO.readFile fname
    let errs = either id (const []) $ do
            score <- first (:[]) $ Parse.parseScore source
            -- TODO other flags?
            JScore.convertScore (integrateConfig config) fname source
                (withSection config score)
    mapM_ Text.IO.putStrLn errs
    pure $ null errs

-- * format

formatScore :: Config -> FilePath -> IO Bool
formatScore config fname = do
    source <- Text.IO.readFile fname
    case withInst . withSection config <$> Parse.parseScore source of
        Left err -> onError $ txt fname <> ": " <> err
        Right score -> do
            -- TODO resolve optionally?
            -- metaBlocks <- resolveEmptyBlocks metaBlocks
            let (lines, errs) = Format.formatScore config.configLaras score
            mapM_ Text.IO.putStrLn lines
            unless (null errs) $ putErrLn ""
            mapM_ (putErrLn . T.showError fname source) errs
            pure $ null errs
    where
    -- Format shows the balungan as written, which is only the balungan
    -- instrument.
    withInst = case config.configInstrument of
        ([], []) -> id
        (insts, toplevelInsts) -> Transform.filterInstruments insts
            . if Toplevel.Balungan `elem` toplevelInsts then id
                else Transform.dropBalungan

-- * dump

data Format = FormatRaw | FormatH | FormatV
    deriving (Show, Eq)

-- | Integrate into an empty Ui.State, and print the blocks it creates.
dumpScore :: Config -> Format -> FilePath -> IO Bool
dumpScore config format fname = do
    source <- Text.IO.readFile fname
    let unerror = either (Left . pretty) (either (Left . Text.unlines) Right)
    result <- pure $ unerror $ Ui.eval Ui.empty $
        -- TODO use exceptions to avoid nesting?
        case withSection config <$> Parse.parseScore source of
            Left err -> pure $ Left [txt fname <> ": " <> err]
            Right score -> do
                result <- JScore.integrateScore (integrateConfig config)
                    fname source score
                case result of
                    Left errs -> pure $ Left errs
                    Right _ -> Right <$> Simple.dumpState
    case result of
        Left err -> onError err
        Right (_, _, blocks) -> do
            blocks <- pure $ map simplify blocks
            case format of
                FormatRaw -> Pretty.pprint blocks
                FormatH -> mapM_ Text.IO.putStrLn $ List.intercalate [""] $
                    map (fmtBlock (Simple.horizontalFormat 16)) blocks
                FormatV -> mapM_ Text.IO.putStrLn $
                    concatMap (fmtBlock (Simple.verticalFormat 6)) blocks
            pure True
    where
    fmtBlock formatter block = formatter stepDur block
        where stepDur = inferStepDur (map snd (snd block))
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

data DbMode
    = DbSearch
    | DbDump -- ^ like DbSearch, but dump in a more diff-friendly format
    | DbDiff
    deriving (Show, Eq)

searchDb :: DbMode -> Config -> Db.Tags -> [FilePath] -> IO Bool
searchDb mode config tags fnames = do
    (errors, entries) <- fmap concat . Either.partitionEithers <$>
        mapM Db.load fnames
    let matches = Db.exactMatches tags $ convertLaras entries
    case mode of
        DbSearch -> Db.printEntries matches
        DbDump -> mapM_ Text.IO.putStr $ List.intersperse "\n" $
            map Db.dumpEntry entries
        -- TODO unclear how to do this, if I want to find closest, then search
        -- entries, even if different instrument etc.  If I want diffs between
        -- e.g. same name, then this would do it.
        DbDiff -> case matches of
            entry : _ -> Db.printDiffs entry matches
            _ -> pure ()
    when (not (null errors)) $ do
        putErrLn ""
        mapM_ putErrLn errors
    pure (null errors)
    where
    convertLaras entries = case config.configLaras of
        Nothing -> entries
        Just laras -> mapMaybe (Db.convertLaras laras) entries

-- * util

onError :: Text -> IO Bool
onError msg = putErrLn msg >> pure False

putErrLn :: Text -> IO ()
putErrLn = Text.IO.hPutStrLn IO.stderr
