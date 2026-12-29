-- Copyright 2024 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

-- | Treat jscores as a DB of patterns.
module Derive.JScore.Db (
    Entry(..)
    , Tags
    , printEntries
    , dumpEntry
    , printDiffs
    , formatTags
    , find
    , exactMatches
    , load
    , parse
    , convertLaras
) where
import qualified Data.List as List
import qualified Data.Map as Map
import qualified Data.Maybe as Maybe
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO

import qualified System.FilePath as FilePath

import qualified Util.Lists as Lists
import qualified Util.Logger as Logger
import qualified Util.Num as Num

import qualified Derive.JScore.Check as Check
import qualified Derive.JScore.Format as Format
import qualified Derive.JScore.Parse as Parse
import qualified Derive.JScore.T as T
import qualified Derive.JScore.Transform as Transform

import           Global


type Error = Text

data Entry = Entry
    { eTags :: Tags
    , eMeta :: Check.Meta
    , eBlock :: Block (Token ())
    } deriving (Show, Eq)

type Block token = T.Block T.Pitch [[token]]
type Token pos = T.Token pos (T.Note T.Pitch ()) T.Rest

type Tags = Map Tag Text
type Tag = Text

printEntries :: [Entry] -> IO ()
printEntries entries = do
    mapM_ Text.IO.putStr $ List.intersperse "\n" $ map formatGroup groups
    when (length groups > 2) $
        putStrLn $ "\nmatches: " <> show (length groups)
    where
    groups = groupEntries entries

dumpEntry :: Entry -> Text
dumpEntry entry = Text.unlines $
    -- Drop file, because we know it, and because the line number changes.
    formatTags (Map.delete "file" entry.eTags)
    : Format.formatTitle entry.eBlock
    : map dumpTrack entry.eBlock.blockTracks

dumpTrack :: [Token a] -> Text
dumpTrack = Text.unwords . map fmt
    where
    fmt = \case
        T.TBarline {} -> "|"
        T.TNote _ n -> pretty n.notePitch <> T.noteSymbols n
        T.TRest _ rest -> pretty rest

printDiffs :: Entry -> [Entry] -> IO ()
printDiffs entry entries = mapM_ (Text.IO.putStr . snd) close
    where
    close = take 4 $ takeWhile ((< 75) . fst) $ findClosest entries entry

groupEntries :: [Entry] -> [[Entry]]
groupEntries =
    Lists.sortOn (sortKey . eTags . head)
    . Lists.groupSort (T.blockTracks . eBlock)
    where
    sortKey tags =
        ( get "instrument"
        , either (const Nothing) Just . T.parseIrama =<< get "irama"
        , get "seleh"
        , get "gatra"
        , get "name"
        )
        where
        get = (`Map.lookup` tags)

-- | Approximate order of interest, same as groupEntries.
tagOrder :: [Tag]
tagOrder = ["instrument", "irama", "seleh", "gatra", "name"]

-- | Format a group of entries which have the same notes.
formatGroup :: [Entry] -> Text
formatGroup entries@(entry0 : _) = Text.unlines $ filter (/="") $ concat
    [ [formatTags common]
    , map ("    "<>) $ map formatTags tags
    , [Text.intercalate " ; " (map (Format.formatTitle . eBlock) entries)]
    , formatBlock fmtPos (eMeta entry0) (eBlock entry0)
    ]
    where
    (common, tags) = second (filter (/= mempty)) $ extractCommon $
        map eTags entries
    fmtPos = const id
formatGroup [] = "<empty>\n" -- unreached

formatBlock :: (pos -> Text -> Text) -> Check.Meta -> Block (Token pos)
    -> [Text]
formatBlock fmtPos meta =
    Format.formatBlock fmtPos (Just meta.mIrama) (Just meta.mInstrument)

formatTags :: Tags -> Text
formatTags = Text.unwords . map format . Lists.sortOn (key . fst) . Map.toList
    where
    format (k, v) = k <> "=" <> v
    key tag = (fromMaybe 9999 $ List.elemIndex tag tagOrder, tag)

-- | Search from more to less specific tags.  The instrument, irama, name, and
-- seleh tags must match, if given.  Then the rest narrow the matches, unless
-- that would leave none.  Gatra is first, so if there is no exact gatra match,
-- any with the same seleh will do.
find :: Tags -> [(Tags, a)] -> [a]
find wanted_ candidates = map snd $ List.foldl' narrow required narrowing
    where
    wanted = Map.adjust (Text.unwords . map unabbr . Text.words) "name" wanted_
    unabbr n = Map.findWithDefault n n unabbreviateName
    required =
        filter (matchTags (Map.restrictKeys wanted requiredKeys) . fst)
            candidates
    narrowing = [Map.singleton k v | k <- keys, Just v <- [Map.lookup k wanted]]
    keys = order ++ filter (`notElem` order)
        (Map.keys (Map.withoutKeys wanted requiredKeys))
    narrow xs tag = case filter (matchTags tag . fst) xs of
        [] -> xs
        ys -> ys
    requiredKeys = Set.fromList ["instrument", "irama", "name", "seleh"]
    order = ["gatra", "final", "chord"]

-- | Tags have the full names, so expand abbreviations before matching.
unabbreviateName :: Map T.Name T.Name
unabbreviateName = Map.fromList
    [(abbr, name) | (name, Just abbr) <- Map.toList Check.standardNames]

exactMatches :: Tags -> [Entry] -> [Entry]
exactMatches wanted = filter (matchTags wanted . eTags)

matchTags :: Tags -> Tags -> Bool
matchTags wanted tags = all match (Map.toList wanted)
    where
    match (k, v) = case Map.lookup k tags of
        Nothing -> False
        -- "name" may be space-separated.
        Just v2 -> all (`elem` Text.words v2) (Text.words v)

load :: FilePath -> IO (Either Error [Entry])
load fname = parse fname <$> Text.IO.readFile fname

parse :: FilePath -> Text -> Either Error [Entry]
parse fname source = first ((txt fname <> ": ") <>) $ do
    score <- Parse.parseScore source
    let (metaBlocks, errs) = Logger.runId $ Check.forDb score
    unless (null errs) $
        Left $ Text.unlines $ map (T.showError fname source) errs
    pure $ scoreEntries fname source metaBlocks

scoreEntries :: FilePath -> Text -> [Either T.Meta (Check.Meta, Check.Block)]
    -> [Entry]
scoreEntries fname source =
    Maybe.catMaybes . snd . List.mapAccumL make mempty
    where
    make tags (Left meta) =
        (uncurry Map.insert (metaToTag meta) tags, Nothing)
    make tags (Right (eMeta, block))
        -- TODO keep it if I can find a match to document the gatra?
        | null block.blockTracks = (tags, Nothing)
        | otherwise = (tags,) $ Just $ Entry
            { eTags = makeTags (fname <> ":" <> line) block <> tags
            , eMeta
            -- Strip out T.Pos, I no longer need the original position and
            -- it'll complicate comparing tracks.
            , eBlock = map (map (T.setTokenPos ())) <$> block
            }
        where
        line = case T.findPos source  block.blockPos of
            Just (_, (line, _)) -> show line
            Nothing -> "?"

makeTags :: FilePath -> Check.Block -> Tags
makeTags fname block =
    Map.insert "file" (txt (FilePath.takeFileName fname)) $
    blockTags block

blockTags :: Block pos -> Tags
blockTags block = Map.fromList $ concat
    [ [("seleh", pretty pc) | Just pc <- [T.seleh (T.blockGatra block)]]
    , [("gatra", gatra)]
    , [("final", pretty p.pitchPc) | Just p <- [block.blockFinal]]
    , [("chord", pretty chord) | Just chord <- [block.blockChord]]
    , [ ("name", Text.unwords (T.blockNames block))
      | not (null (T.blockNames block))
      ]
    ]
    where
    gatra = mconcat
        [ maybe "." (pretty . T.pitchPc) pitch
        | T.BNote pitch _ <- T.gatraNotes block.blockGatra
        ]

metaToTag :: T.Meta -> (Tag, Text)
metaToTag = \case
    T.Form a -> ("form", T.formEnum a)
    T.Instrument a -> ("instrument", T.instrumentEnum a)
    T.Irama a -> ("irama", T.iramaEnum a)
    T.Laras a -> ("orig-laras", T.larasEnum a)
    T.Piece a -> ("piece", a)
    T.Section a -> ("section", a)
    T.Source a -> ("source", a)

-- * convert laras

-- | Try to convert an Entry to a different T.Laras.
convertLaras :: T.Laras -> Entry -> Maybe Entry
convertLaras laras entry
    | laras == Check.mLaras meta = pure entry
    | otherwise = do
        trans <- Transform.convertLaras (Check.mLaras meta) laras
        pure $ updatePitchTags $ entry
            { eBlock = Format.transformBlock trans (eBlock entry)
            , eMeta = meta { Check.mLaras = laras }
            }
    where meta = eMeta entry

-- | Scale convert may have changed seleh and names.
-- TODO but ones hardcoded in the name gantung-1 seleh-1 etc. won't change
updatePitchTags :: Entry -> Entry
updatePitchTags entry =
    entry { eTags = blockTags (eBlock entry) <> eTags entry }

-- * diff

findClosest :: [Entry] -> Entry -> [(Int, Text)]
findClosest entries entry =
    map showDiff $ Lists.sortOn (fst . fst) $
        Lists.keyOnJust (diffEntries entry) entries
    where
    showDiff ((distance, (_tracks1, tracks2)), entry) =
        (distance,) $ Text.unlines
            [ showt distance <> ": " <> formatTags (eTags entry)
            , tracks2
            ]

diffEntries :: Entry -> Entry -> Maybe (Int, (Text, Text))
diffEntries e1 e2 = make <$> diffTracks (tracksOf e1) (tracksOf e2)
    where
    make (tracks1, tracks2) = (distance tracks1, fmt tracks1 tracks2)
    fmt tracks1 tracks2 =
        ( Text.unlines $ formatBlock fmtPos (eMeta e1)
            ((eBlock e1) { T.blockTracks = tracks1 })
        , Text.unlines $ formatBlock fmtPos (eMeta e2)
            ((eBlock e2) { T.blockTracks = tracks2 })
        )
    tracksOf = T.blockTracks . eBlock
    distance = Num.sum
        . map (Num.sum . map (\t -> if T.tokenPos t then 0 else 1))
    fmtPos True t = t
    fmtPos False t = redColor <> t <> vt100Normal

redColor :: Text
redColor = "\ESC[31m" -- red

vt100Normal :: Text
vt100Normal = "\ESC[m\ESC[m"

diffTracks :: [[Token ()]] -> [[Token ()]]
    -> Maybe ([[Token Bool]], [[Token Bool]])
diffTracks tracks1 tracks2
    -- Must have same number of hands!
    | length tracks1 /= length tracks2 = Nothing
    | otherwise = unzip <$> mapM track (zip tracks1 tracks2)
    where
    track (track1, track2)
        -- Check.normalizeBarlines should have made them all 8.
        | length track1 /= length track2 = Nothing
        | otherwise = Just $ unzip $ zipWith diffTokens track1 track2

diffTokens :: Token () -> Token () -> (Token Bool, Token Bool)
diffTokens t1 t2 = (set t1, set t2)
    where set = T.setTokenPos (t1 == t2)

-- * util

-- | Extract the identical (k, a) pairs from the maps.
extractCommon :: (Ord k, Ord a) => [Map k a] -> (Map k a, [Map k a])
extractCommon ms = (common, map (`Map.withoutKeys` keys) ms)
    where
    keys = Set.fromAscList $ map fst $ Set.toAscList pairs
    pairs = case map (Set.fromList . Map.toList) ms of
        m : ms -> foldl' Set.intersection m ms
        [] -> mempty
    common = Map.fromAscList $ Set.toAscList pairs

-- -- intersection where key and values are equal.
-- -- could do Set (Key, Val), then intersect
-- t0 = extractCommon
--     [ Map.fromList [('a', 1), ('b', 2)]
--     , Map.fromList [('a', 1), ('b', 3), ('c', 3)]
--     ]
