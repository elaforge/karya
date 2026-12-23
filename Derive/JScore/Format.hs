-- Copyright 2024 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt
module Derive.JScore.Format (
    formatFile
    , formatScore
    , formatBlock
    , formatTitle
    , formatGatra

    , transformBlock
) where
import qualified Data.Maybe as Maybe
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO

import qualified Util.Lists as Lists
import qualified Util.Logger as Logger
import qualified Derive.JScore.Check as Check
import qualified Derive.JScore.Parse as Parse
import qualified Derive.JScore.T as T

import           Global


type Block tracks = T.Block T.Pitch tracks
type Token pos dur rest = T.Token pos (T.Note T.Pitch dur) rest

-- | Format the score, converted to the given laras, or its first one.
formatFile :: Maybe T.Laras -> FilePath -> IO ()
formatFile toLaras fname =
    printScore fname toLaras =<< Text.IO.readFile fname

printScore :: FilePath -> Maybe T.Laras -> Text -> IO ()
printScore fname toLaras source = case Parse.parseScore source of
    Left err -> Text.IO.putStrLn err
    Right score -> do
        mapM_ Text.IO.putStrLn lines
        mapM_ (Text.IO.putStrLn . T.showError fname source) errs
        where (lines, errs) = formatScore toLaras score
        -- TODO interleave the errs with the lines

data FormatState = FormatState
    { stateMetas :: [T.Meta]
    , statePrevIsBlock :: Bool -- ^ if I just printed a Block, for whitespace
    }

-- | Format a T.Score to print.  This is does some Checks but doesn't
-- normalize down to Time, because it's more like normalization than lowering.
-- All parts are converted to the given laras, or the score's first one.
formatScore :: Maybe T.Laras -> T.ParsedScore -> ([Text], [T.Error])
formatScore toLaras score = (formatToplevels balungan state toplevels, errs)
    where
    (T.Score toplevels, errs) = Logger.runId $ Check.forFormat laras score
    laras = toLaras <|> Check.firstLaras score
    balungan = formatBalungan
        [ (section, gatras)
        | (Just section, gatras)
            <- Check.convertBalungan laras (Check.scoreBalungan score)
        ]
    state = FormatState { stateMetas = [], statePrevIsBlock = False }

formatToplevels :: [Text] -> FormatState -> [(T.Pos, T.Toplevel Check.Block)]
    -> [Text]
formatToplevels balungan = go
    where
    go state = \case
        [] -> []
        -- Not mapAccumL because it collects future tops.
        -- Metas with nothing after them apply to nothing, e.g. if parts were
        -- filtered out.
        (_, T.ToplevelMeta m) : tops
            | null rest -> []
            | otherwise -> concat
                [ separate state
                , formatMetas metas
                , go state2 rest
                ]
            where
            (metas, rest) = first (m:) $ Lists.spanWhile isMeta tops
            isMeta = \case
                (_, T.ToplevelMeta meta) -> Just meta
                _ -> Nothing
            state2 = state
                { stateMetas = reverse metas ++ stateMetas state
                , statePrevIsBlock = False
                }
        -- Since the balungan is formatted by the caller, this is just
        -- a placemarker where to put it.  Check should have verified only one.
        (_, T.ToplevelBalungan {}) : tops -> concat
            [ separate state
            , balungan
            , go (state { statePrevIsBlock = True }) tops
            ]
        (_, T.BlockDefinition block) : tops ->
            formatTitleBlock state block
            ++ go (state { statePrevIsBlock = True }) tops
    separate s = if statePrevIsBlock s then [""] else []

formatBalungan :: [(T.Section, [T.Gatra T.Pitch])] -> [Text]
formatBalungan sections = "## Balungan" : concatMap fmt sections
    where
    fmt (section, gatras) =
        Text.justifyLeft width ' ' (">" <> section)
            <> fromMaybe "" (Lists.head lines)
            : map (Text.replicate width " " <>) (drop 1 lines)
        where
        lines = map (Text.unwords . map formatGatra) $ Lists.chunked 4 gatras
    width = 1 + maximum (1 : map ((+1) . Text.length . fst) sections)

{- | Format a group of adjacent metas as headings:

    > # form piece, laras [source]
    > ## instrument
    > ### section - irama

    Any that are missing are omitted.  If a meta is given more than once, the
    last one wins, since the earlier ones had no effect.
-}
formatMetas :: [T.Meta] -> [Text]
formatMetas metas = filter (/="")
    [ heading "#" $ Text.unwords $ filter (/="")
        [ Text.intercalate ", " $ filter (/="")
            [ Text.unwords (Maybe.catMaybes [form, piece])
            , fromMaybe "" laras
            ]
        , maybe "" (\s -> "[" <> s <> "]") source
        ]
    , heading "##" $ fromMaybe "" instrument
    , heading "###" $
        Text.intercalate " - " (Maybe.catMaybes [section, irama])
    ]
    where
    heading prefix text
        | Text.null text = ""
        | otherwise = prefix <> " " <> text
    get f = fmap capWords $ Lists.last (mapMaybe f metas)
    form = get $ \case
        T.Form a -> Just (T.formEnum a)
        _ -> Nothing
    piece = get $ \case
        T.Piece a -> Just a
        _ -> Nothing
    laras = get $ \case
        T.Laras a -> Just (T.larasEnum a)
        _ -> Nothing
    source = get $ \case
        T.Source a -> Just a
        _ -> Nothing
    instrument = get $ \case
        T.Instrument a -> Just (T.instrumentEnum a)
        _ -> Nothing
    section = get $ \case
        T.Section a -> Just a
        _ -> Nothing
    irama = get $ \case
        T.Irama a -> Just (T.iramaEnum a)
        _ -> Nothing
    capWords = Text.toTitle . Text.unwords . Text.splitOn "-"

formatTitleBlock :: FormatState -> Check.Block -> [Text]
formatTitleBlock state block =
    formatTitle block : formatBlock (const id) irama inst block
    where
    irama = Lists.head [i | T.Irama i <- metas]
    inst = Lists.head [i | T.Instrument i <- metas]
    metas = stateMetas state

transformBlock :: (T.Pitch -> T.Pitch) -> Block [[Token pos dur rest]]
    -> Block [[Token pos dur rest]]
transformBlock trans block = block
    { T.blockGatra = trans <$> block.blockGatra
    , T.blockFinal = trans <$> block.blockFinal
    , T.blockTracks = map (T.mapPitch trans) (T.blockTracks block)
    }

formatBlock :: (pos -> Text -> Text) -> Maybe T.Irama -> Maybe T.Instrument
    -> Block [[Token pos dur T.Rest]] -> [Text]
formatBlock fmtPos irama inst block =
    map (("    "<>) . formatTokens fmtPos bias) (T.blockTracks block)
    where
    bias = fromMaybe Check.BiasStart $ Check.instrumentBias <$> inst <*> irama

formatTitle :: Block tracks -> Text
formatTitle block = Text.unwords $ filter (/="")
    [ formatGatra blockGatra
    , Text.unwords blockNames
    , maybe "" transition block.blockTransition
    , if inferred == "" then "" else "[" <> inferred <> "]"
    ]
    where
    inferred = Text.unwords $ filter (/="")
        [ maybe "" pretty blockChord
        , maybe "" (Text.singleton . T.pcChar . T.pitchPc) blockFinal
        ]
    T.Block { blockGatra, blockNames, blockChord, blockFinal } = block
    transition (trans, section) = case trans of
        T.From -> "<-" <> section
        T.To -> "->" <> section

formatGatra :: T.Gatra T.Pitch -> Text
formatGatra = mconcatMap T.prettyBalunganNote . T.gatraNotes

formatTokens :: (pos -> Text -> Text) -> Check.Bias -> [Token pos dur T.Rest]
    -> Text
formatTokens fmtPos bias = mconcat . go
    where
    go ts = zipWith (formatToken fmtPos) beats pre ++ case post of
        [] -> []
        bar : post -> formatToken fmtPos True bar : go post
        where
        beats
            | length pre >= 8 = cycle $ case bias of
                Check.BiasStart -> [True, False]
                Check.BiasEnd -> [False, True]
            | otherwise = repeat True
        (pre, post) = break isBarline ts
    isBarline (T.TBarline {}) = True
    isBarline _ = False

formatToken :: (pos -> Text -> Text) -> Bool -> Token pos dur T.Rest -> Text
formatToken fmtPos onBeat = \case
    T.TBarline {} -> " " <> verticalLine <> " "
    T.TRest pos (T.Rest { restSustain })
        | onBeat -> fmtPos pos $ if restSustain then "." else "_"
        | otherwise -> " "
    T.TNote pos n -> fmtPos pos $ T.prettyPitch (T.notePitch n)
        <> if T.noteZeroDuration n then slash else ""
    where
    verticalLine = "\x2502" -- Box Drawings Light Vertical
    slash = if useSlash
        then "\x0338" -- COMBINING LONG SOLIDUS OVERLAY
        else "\x0336" -- COMBINING LONG STROKE OVERLAY
    useSlash = True
