-- Copyright 2023 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

{-# LANGUAGE OverloadedRecordDot #-}
{- | Similar to "Derive.TScore.Parse", but specialized for javanese notation.

    - Use numbers for pitches instead of letters.  Infer octave based on
    instrument, and ' ,
    - Parse notes without spaces.  Possible because pitch is a single digit.
    - Trailing / for damped notes.
    - Use . for continued pitch, _ for rest.  Usually duration is implicit.
    But inferring gender style from pipilan seems complicated.
    - Can't use . for low if I use it for rest!  Or , and ' like lilypond?
    - Infer left and right hand for instruments.
    - Associate tags (irama, name, balungan, prev seleh, seleh)
    - Switch laras and pathet, e.g. slendro manyura to pelog barang.
    - "|" is the same.  I could use || for gatra if I have multiple gatra things
        (puthut gelut?  or just have two separate calls?)
    - Bar | is optional in TS, but I could make it required to infer rhythm.
    - Biggest difference is to infer durations.  This limits | ability to catch
    errors, but since I only allow 4 and 8, not really.  With explicit dots
    it's easy, parse all notes in the measure, check for 4 or 8.  With implicit
    trailing dots I have to remember spaces and require space separation.

    How to do tempo?  Hard to draw overbars.
    In tanggung, one bar is 2 notes.
    In dadi, one bar is 1 note.
    In wiled, one bar is 1 note.

    TODO it would be nicer if this were simply a subset of normal tscore.
    Not sure if possible.  At the least it should reuse as much as possible
    of Check, and all of TScore.
-}
module Derive.JScore.JScore (
    integrateFile
    , integrate
    , integrateScore
    , convertSource
    -- TESTING
    , ConvertedBlock(..)
    , convertScore
) where
import qualified Data.List as List
import qualified Data.List.NonEmpty as NonEmpty
import qualified Data.Map as Map
import qualified Data.Maybe as Maybe
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO

import qualified Util.Lists as Lists
import qualified Util.Logger as Logger
import qualified Util.Maps as Maps
import qualified Util.Num as Num

import qualified Cmd.Integrate.Convert as Convert
import qualified Cmd.Integrate.Manual as Manual
import qualified Cmd.Ruler.Gong as Gong
import qualified Cmd.Ruler.RulerUtil as RulerUtil

import qualified Derive.JScore.Check as Check
import qualified Derive.JScore.Parse as Parse
import qualified Derive.JScore.T as T

import qualified Ui.Block as Block
import qualified Ui.Event as Event
import qualified Ui.Id as Id
import qualified Ui.Meter.Meter as Meter
import qualified Ui.Ruler as Ruler
import qualified Ui.Transform as Transform
import qualified Ui.Ui as Ui

import           Global
import           Types


-- * integrate

data ConvertedBlock = ConvertedBlock
    { blockName :: Text
    -- | Identity of the block across integrates, see 'blockKeys'.
    , blockKey :: Block.SourceKey
    , blockTracks :: Convert.Tracks
    -- | Duration of the block, for its ruler.  A gatra is 4t, see
    -- 'gatraDuration'.
    , blockDuration :: T.Time
    } deriving (Show, Eq)

type Error = Text

-- | SourceKey of the toplevel block.  Gatra blocks get 'blockKeys'.
sourceKey :: Block.SourceKey
sourceKey = "jscore"

integrateFile :: (MonadIO m, Ui.M m) => FilePath
    -> m (Either [Text] (Maybe BlockId, [BlockId]))
integrateFile fname = integrate fname =<< liftIO (Text.IO.readFile fname)

integrate :: Ui.M m => FilePath -> Text
    -> m (Either [Text] (Maybe BlockId, [BlockId]))
integrate fname source =
    either (pure . Left . (:[])) (integrateScore Nothing fname source)
        (Parse.parseScore source)

-- | Like 'integrate', but with an already parsed score.  The source is still
-- needed for error positions.  Parts are converted to the given laras, or the
-- score's first one.
integrateScore :: Ui.M m => Maybe T.Laras -> FilePath -> Text -> T.ParsedScore
    -> m (Either [Text] (Maybe BlockId, [BlockId]))
integrateScore toLaras fname source score =
    case convertScore toLaras fname source score of
    Left errors -> pure $ Left errors
    Right (toplevel, blocks) -> do
        ns <- Ui.getNamespace
        renameBlocks ns blocks
        let toplevelId = blockIdOf ns toplevel
        toplevelRid <- toplevelRuler toplevelId $
            ceiling (blockDuration toplevel / 4)
        toplevelBid <- integrateBlock toplevelTitle toplevelRid toplevel
        gatraBids <- forM blocks $ \b -> do
            rulerId <- gatraRuler ns (blockDuration b)
            integrateBlock "" rulerId b
        pure $ Right (toplevelBid, Maybe.catMaybes gatraBids)

getRuler :: Ui.M m => Id.Id -> Meter.Meter -> m RulerId
getRuler rulerId meter = Ui.lookupRuler (Id.RulerId rulerId) >>= \case
    Just _ -> pure (Id.RulerId rulerId)
    Nothing -> Ui.createRuler rulerId (Ruler.meterRuler meter)

-- | A ruler for whole gatras.  Usually it's one gatra, but a buko can be
-- longer.
gatraRuler :: Ui.M m => Id.Namespace -> T.Time -> m RulerId
gatraRuler ns dur = getRuler
    (Id.id ns (if n == 1 then "gatra" else "gatra-" <> showt n))
    (Meter.modifySections (concat . replicate n) Gong.gatra)
    where n = max 1 (ceiling (dur / 4))

toplevelRuler :: Ui.M m => BlockId -> Int -> m RulerId
toplevelRuler blockId gatras = RulerUtil.replace blockId $ const $ Right $
    Ruler.meterRuler $ Gong.java lines
    where
    lines = ceiling (fromIntegral gatras / 2)
    -- TODO hardcoded 2 gatras / kenong, but it depends on form
    -- I guess there should be %form=ketawang

-- | A gatra's final notes land on the end of its block, and how long they
-- last depends on the gatra that follows.  They are left at 0 duration, so
-- the note call gives them 'Derive.Flags.inferDuration', and the toplevel's
-- cancel postproc extends them to the next note in the same hand.
toplevelTitle :: Text
toplevelTitle = "cancel"

integrateBlock :: Ui.M m => Text -> RulerId -> ConvertedBlock
    -> m (Maybe BlockId)
integrateBlock title rulerId block = do
    ns <- Ui.getNamespace
    Manual.block block.blockKey (blockIdOf ns block) rulerId title
        block.blockTracks

blockIdOf :: Id.Namespace -> ConvertedBlock -> BlockId
blockIdOf ns block = Id.makeUnchecked $ Id.id ns block.blockName

-- | Block names describe their contents, so they change when the contents
-- do.  But identity is 'blockKey', so if a block with this key already exists
-- under a different name, rename it first so the integrate merges into it.
--
-- A rename whose destination is taken by a block that isn't itself being
-- renamed is skipped, so 'Manual.block' will complain about it.
--
-- The key can change too, e.g. if the section changes.  So if no block has
-- the key, fall back to the name, see 'findAdoptions'.
renameBlocks :: Ui.M m => Id.Namespace -> [ConvertedBlock] -> m ()
renameBlocks ns blocks = do
    old <- Ui.gets Ui.stateBlocks
    let renames = findRenames ns old blocks
    unless (null renames) $ Transform.mapBlockIds $ \id ->
        maybe id Id.unpackId (lookup (Id.BlockId id) renames)
    -- TODO not sure I actually need this, if not just remove findAdoptions
    renamed <- Ui.gets Ui.stateBlocks
    forM_ (findAdoptions ns renamed blocks) $ \(blockId, from, to) -> do
        dests <- Ui.require ("no integrated " <> showt from) $
            Map.lookup from . Block.blockIntegratedManual
                =<< Map.lookup blockId renamed
        Ui.setIntegratedManual blockId from Nothing
        Ui.setIntegratedManual blockId to (Just dests)

-- | If no block has a block's key, but a block with its name exists and only
-- has jscore keys that this integrate doesn't produce, then those keys are
-- orphaned, e.g. by a section change or the old single key, so adopt the
-- block by moving its integration to the new key.
findAdoptions :: Id.Namespace -> Map BlockId Block.Block -> [ConvertedBlock]
    -> [(BlockId, Block.SourceKey, Block.SourceKey)]
findAdoptions ns old blocks =
    [ (blockId, orphan, block.blockKey)
    | block <- blocks
    , block.blockKey `Set.notMember` existing
    , let blockId = blockIdOf ns block
    , Just exist <- [Map.lookup blockId old]
    , let keys = Map.keys (Block.blockIntegratedManual exist)
    , not (any (`Set.member` produced) keys)
    , orphan : _ <- [filter (sourceKey `Text.isPrefixOf`) keys]
    ]
    where
    produced = Set.fromList (map (.blockKey) blocks)
    existing = Set.fromList $
        concatMap (Map.keys . Block.blockIntegratedManual) (Map.elems old)

findRenames :: Id.Namespace -> Map BlockId Block.Block -> [ConvertedBlock]
    -> [(BlockId, BlockId)]
findRenames ns old blocks = go candidates
    where
    go renames
        | length free == length renames = renames
        | otherwise = go free
        where
        free = filter (isFree . snd) renames
        isFree new = Map.notMember new old || new `elem` map fst renames
    candidates =
        [ (oldId, newId)
        | block <- blocks
        , Just oldId <- [Map.lookup block.blockKey byKey]
        , let newId = blockIdOf ns block
        , oldId /= newId
        ]
    byKey = Map.fromList
        [ (key, blockId)
        | (blockId, block) <- Map.toList old
        , key <- Map.keys (Block.blockIntegratedManual block)
        ]

type Block = T.Block T.Pitch [[(T.Time, T.Note T.Pitch T.Time)]]

convertSource :: FilePath -> Text
    -> Either [Error] (ConvertedBlock, [ConvertedBlock])
convertSource fname code =
    convertScore Nothing fname code =<< first (:[]) (Parse.parseScore code)

convertScore :: Maybe T.Laras -> FilePath -> Text -> T.ParsedScore
    -> Either [Error] (ConvertedBlock, [ConvertedBlock])
convertScore toLaras fname code score = do
    let ((blocks, balungan), errors) = Logger.runId $
            Check.forIntegrate (toLaras <|> Check.firstLaras score) score
    unless (null errors) $ Left $ map (T.showError fname code) errors
    let keys = blockKeys (map fst blocks)
        explicit = map (not . null . T.blockTracks . snd) blocks
    blocks <- first (map mkError) $ resolveBlocks blocks
    let toplevel = generateToplevel (fromMaybe [] balungan) blocks
    pure
        ( toplevel
        , map (uncurry convertBlock) $ uniqueNames $ zip3 keys explicit blocks
        )
    where
    mkError (msg, []) = T.showError fname code $ T.Error Nothing msg
    -- Yes this will format weird, and ParseM does support multiple positions,
    -- but not worth it right now.  Why do I have multiple positions?
    mkError (msg, p:ps) = T.showErrors fname code $
        T.Error (Just p) msg : [T.Error (Just p) "" | p <- ps]

{- | A block's identity is its position: the instrument, laras, irama,
    section, and index within that.  Unlike the name, this doesn't change when
    the block's notes change, and the balungan the parts follow is fixed, so
    positions rarely change.
-}
blockKeys :: [Check.Meta] -> [Block.SourceKey]
blockKeys = snd . List.mapAccumL next Map.empty . map position
    where
    next counts pos =
        (Map.insert pos (n + 1) counts, pos <> " " <> showt n)
        where n = Map.findWithDefault (0 :: Int) pos counts
    position meta = Text.unwords
        [ sourceKey
        , T.instrumentEnum meta.mInstrument
        , T.larasEnum meta.mLaras
        , T.iramaEnum meta.mIrama
        , fromMaybe "-" meta.mSection
        ]

-- | Blocks to integrate.  'disambiguateNames' gives blocks with the same name
-- the same notes, so only one is needed.  Its key is the first one written
-- out, rather than one copied by 'resolveEmptyBlocks'.  Blocks with no notes
-- are 'Check.specialNames', which aren't integrated.
uniqueNames :: [(key, Bool, (meta, Block))] -> [(key, (meta, Block))]
uniqueNames = map pick
    . Lists.groupStable (T.blockNames . snd . thd)
    . filter (not . null . T.blockTracks . snd . thd)
    where
    pick group@(g :| _) = (\(k, _, b) -> (k, b)) $
        fromMaybe g $ List.find (\(_, e, _) -> e) (NonEmpty.toList group)
    thd (_, _, c) = c

-- | The balungan has been checked against the instruments by
-- 'Check.forIntegrate', so it can be trusted to line up with them.
generateToplevel :: [(Maybe T.Section, [T.Gatra T.Pitch])]
    -> [(Check.Meta, Block)] -> ConvertedBlock
generateToplevel balungan blocks = ConvertedBlock
    { blockName = toplevelName
    , blockKey = sourceKey
    , blockTracks = balunganTrack gatras
        -- Only if the balungan marks gong or kenong.
        : filter (not . null . Convert.trackEvents . fst)
            [gongTrack gatras, kenongTrack end gatras]
        ++ [(instTrack inst timed, []) | (inst, timed) <- byInst]
    , blockDuration = end
    }
    where
    end = maybe 0 (\(t, (_, g)) -> t + gatraDuration g) (Lists.last gatras)
    -- The balungan doesn't include bukos, so add the longest one.  A buko
    -- may be longer than its gatra, so the gatra goes at its end.  Each
    -- section name goes on its first gatra.
    gatras = bukoGatras ++ zip (scanl (+) start (map (gatraDuration . snd) bal))
        bal
    bal = concat
        [zip (section : repeat Nothing) gatras | (section, gatras) <- balungan]
    bukoGatras =
        [ (t + blockLength b - gatraDuration g, (Nothing, g))
        | (t, b) <- place buko, let g = T.blockGatra b
        ]
    buko = fromMaybe [] $ Lists.maximumOn (Num.sum . map blockLength)
        (map (takeWhile isBuko . snd) grouped)
    byInst = map (second place) grouped
    grouped = map (second (map snd)) $
        Lists.keyedGroupSort (Check.mInstrument . fst) blocks
    -- Each instrument's blocks follow each other.  A buko is optional and
    -- has its own length, so each instrument's buko ends where the longest
    -- one does.
    place blocks = zip
        (scanl (+) (start - bukoDur blocks) (map blockLength blocks))
        blocks
    start = maximum (0 : map (bukoDur . snd) grouped)
    bukoDur = Num.sum . map blockLength . takeWhile isBuko
    instTrack inst timed = Convert.Track
        { trackTitle = ">" <> instrumentName inst
        , trackEvents =
            [ Event.event
                (trackTime t)
                (trackTime (blockLength block))
                (toName (T.blockNames block))
            | (t, block) <- timed
            , case block.blockNames of
                [name] -> name `Set.notMember` Check.specialNames
                _ -> True
            ]
        }

-- | Names have been through 'encodeName', so they have an instrument and
-- irama prefix.
isBuko :: T.Block pitch tracks -> Bool
isBuko = (Check.bukoName `elem`) . T.blockNames

-- | A block is as long as its gatra, except a buko, which has an arbitrary
-- length.  Since it's end biased, its last note is on its last beat.
blockLength :: Block -> T.Time
blockLength block
    | isBuko block = maximum $
        blockGatraDuration block : map fst (concat (T.blockTracks block))
    | otherwise = blockGatraDuration block

toplevelName :: Text
toplevelName = "score"

-- | Each balungan note is 1t, so a gatra is 4t.
gatraDuration :: T.Gatra pitch -> T.Time
gatraDuration = fromIntegral . length . T.gatraNotes

blockGatraDuration :: T.Block pitch tracks -> T.Time
blockGatraDuration = gatraDuration . T.blockGatra

-- | The balungan as a note track and its pitch track.
balunganTrack :: [(T.Time, (Maybe T.Section, T.Gatra T.Pitch))]
    -> (Convert.Track, [Convert.Track])
balunganTrack gatras =
    ( Convert.Track
        { trackTitle = ">", trackEvents = map note (Lists.zipNext notes) }
    , [Convert.Track { trackTitle = "*", trackEvents = map pitch notes }]
    )
    where
    notes = concatMap gatraNotes gatras
    gatraNotes (start, (mbSection, gatra)) =
        zipWith (\section (t, p) -> (t, section, p))
            (mbSection : repeat Nothing)
            [ (t, p)
            | (t, T.BNote (Just p) _)
                <- zip (Lists.range_ (start + 1) 1) (T.gatraNotes gatra)
            ]
    -- Perhaps sections should be different sub-blocks, but for now I'll
    -- just put them in comments.  Each note lasts until the next, and the
    -- last is at the end of the block.
    note ((t, mbSection, _), next) = Event.event (trackTime t)
        (maybe 0 (\(nt, _, _) -> trackTime (nt - t)) next)
        (maybe "" ("-- " <>) mbSection)
    pitch (t, _, p) = Event.event (trackTime t) 0 $
        convertPitch (T.addOct balunganOctave p)

-- | A zero duration "O" for each balungan note marked as gong.
gongTrack :: [(T.Time, (Maybe T.Section, T.Gatra T.Pitch))]
    -> (Convert.Track, [Convert.Track])
gongTrack gatras =
    ( Convert.Track
        { trackTitle = ">gong"
        , trackEvents =
            [ Event.event (trackTime t) 0 "O"
            | (t, T.BNote _ (Just T.Gong)) <- annotatedNotes gatras
            ]
        }
    , []
    )

-- | A note for each balungan note marked as kenong or gong, with the
-- balungan's pitch in octave 3.  If the note is a rest, it's the previous
-- pitch.  Each lasts until the next one, or the end of the block.
kenongTrack :: T.Time -> [(T.Time, (Maybe T.Section, T.Gatra T.Pitch))]
    -> (Convert.Track, [Convert.Track])
kenongTrack end gatras =
    ( Convert.Track
        { trackTitle = ">kenong"
        , trackEvents =
            [ Event.event (trackTime t) (trackTime (next - t)) ""
            | ((t, _), next) <- zip notes (drop 1 (map fst notes) ++ [end])
            ]
        }
    , [ Convert.Track
        { trackTitle = "*"
        , trackEvents =
            [ Event.event (trackTime t) 0 (convertPitch (T.Pitch 3 pc))
            | (t, pc) <- notes
            ]
        }
      ]
    )
    where
    notes = Maybe.catMaybes $ snd $
        List.mapAccumL note Nothing (annotatedNotes gatras)
    note prev (t, T.BNote mbPitch annot) = (pc, (t,) <$> hit)
        where
        pc = (T.pitchPc <$> mbPitch) <|> prev
        hit | Maybe.isJust annot = pc
            | otherwise = Nothing

-- | Each balungan note with its time, at the end of its beat.
annotatedNotes :: [(T.Time, (Maybe T.Section, T.Gatra T.Pitch))]
    -> [(T.Time, T.BNote T.Pitch)]
annotatedNotes gatras =
    [ (t, note)
    | (start, (_, gatra)) <- gatras
    , (t, note) <- zip (Lists.range_ (start + 1) 1) (T.gatraNotes gatra)
    ]

-- | Absolute octave of the balungan's center octave, like
-- 'Check.instrumentOctave'.  TODO it should be without octave, and
-- let balungan instruments wrap?
balunganOctave :: T.Octave
balunganOctave = 3

resolveBlocks :: [(Check.Meta, Block)]
    -> Either [(Error, [T.Pos])] [(Check.Meta, Block)]
resolveBlocks blocks = do
    blocks <- resolveEmptyBlocks blocks
    blocks <- pure $ disambiguateNames $ encodeNames blocks
    let errs = checkDuplicates (map snd blocks)
    unless (null errs) $ Left errs
    pure blocks

-- | Check for blocks given the same name but have different tracks.
-- 'disambiguateNames' should have prevented this, unless a disambiguated name
-- collides with another one.
checkDuplicates :: [Block] -> [(Error, [T.Pos])]
checkDuplicates blocks =
    map make $ filter ((>1) . length . snd) $ Map.toList byName
    where
    byName = Lists.uniqueOn T.blockTracks <$>
        Maps.multimap (Lists.keyOn T.blockNames blocks)
    make (name, blocks) =
        ( "multiple differing blocks with name " <> toName name
            <> ":\n" <> Text.unlines (map (pretty . T.blockTracks) blocks)
        , map T.blockPos blocks
        )

closestMatch :: Bool
closestMatch = True

resolveEmptyBlocks :: Eq meta => [(meta, Block)]
    -> Either [(Error, [T.Pos])] [(meta, Block)]
resolveEmptyBlocks metaBlocks = mapM resolve metaBlocks
    where
    resolve (meta, block)
        | not (null block.blockTracks) = pure (meta, block)
        | [name] <- block.blockNames, name `Set.member` Check.specialNames =
            pure (meta, block)
    resolve (meta, block) = case find block candidates of
        [] -> Left $ (:[])
            ( prefix <> "no matches, candidates: " <> commas close
            , [block.blockPos]
            )
        -- This makes the blocks identical, relying on encodeNames to merge
        -- them.  This seems wasteful, but actually we could have written out
        -- blocks being identical too.
        [other] -> pure $ (meta,) $ other -- copy everything except gatra
            { T.blockGatra = block.blockGatra
            , T.blockPos = block.blockPos
            }
        others
            | closestMatch -> let other = last others in pure $ (meta,) $ other
                { T.blockGatra = block.blockGatra
                , T.blockPos = block.blockPos
                }
            | otherwise -> Left $ (:[])
                ( prefix <> "multiple matches: " <> matches
                , block.blockPos : map (.blockPos) others
                )
            where
            matches = commas $ Lists.unique $ map blockCompleteName others
        where
        candidates = filter (not . null . (.blockTracks)) $
            map snd (filter ((== meta) . fst) metaBlocks)
        close = Lists.unique $ map (blockCompleteName . snd) $
            samePrefix block.blockNames $ Lists.keyOn (.blockNames) candidates
        prefix = if null block.blockNames then ""
            else toName block.blockNames <> ": "
    commas = Text.intercalate ", "

samePrefix :: Eq a => [a] -> [([a], b)] -> [([a], b)]
samePrefix names others =
    go (minimum $ length names : map (length . fst) others)
    where
    go prefixLen
        | prefixLen <= 0 = others
        | null matches = go (prefixLen - 1)
        | otherwise = matches
        where
        matches = filter ((== take prefixLen names) . take prefixLen . fst)
            others

-- | Search for matching blocks.
find :: Ord tracks => T.Block T.Pitch tracks -> [T.Block T.Pitch tracks]
    -> [T.Block T.Pitch tracks]
find block =
    Lists.uniqueOn (.blockTracks)
    -- Otherwise we like matches with exact same pitches.
    . narrowIf (Just . gatraPitches . (.blockGatra))
    -- A gatra with only one pitch is a better match than ones with multiple.
    . narrowIf (gatraGantung . (.blockGatra))
    . narrowIf (T.seleh . (.blockGatra))
    -- If block has chord or seleh, insist match on those.
    . filterIf (.blockSeleh) . filterIf (.blockChord)
    . filter ((block.blockNames ==) . (.blockNames))
    where
    filterIf get = maybe id (\a -> filter ((Just a ==) . get)) (get block)
    narrowIf get = maybe id (\a -> narrow ((Just a ==) . get)) (get block)
    -- Narrow only if there are multiple matches.
    narrow f xs@(_:_:_) = case filter f xs of
        [] -> xs
        ys -> ys
    narrow _ xs = xs

gatraGantung :: Eq pitch => T.Gatra pitch -> Maybe pitch
gatraGantung gatra = case Maybe.catMaybes (gatraPitches gatra) of
    [p] -> Just p
    p : ps | all (==p) ps -> Just p
    _ -> Nothing

gatraPitches :: T.Gatra pitch -> [Maybe pitch]
gatraPitches gatra = [p | T.BNote p _ <- T.gatraNotes gatra]

encodeNames :: [(Check.Meta, Block)] -> [(Check.Meta, Block)]
encodeNames = map set
    where
    set (meta, block) = (meta,) $ block { T.blockNames = encodeName meta block }

-- | Block names must be unique and should be short.  Prefix instrument and
-- irama, and abbreviate names.
encodeName :: Check.Meta -> T.Block T.Pitch tracks -> [T.Name]
encodeName (Check.Meta { mIrama, mInstrument }) block
    | [name] <- names, name `Set.member` Check.specialNames = names
    | otherwise = prefix ++ case names of
        [] | Just c <- seleh -> ["seleh", c]
        ["gantung"] | Just c <- seleh -> ["gantung", c]
        _ -> map abbreviate names ++ suffix
    where
    names = block.blockNames
    prefix = [instrumentName mInstrument, iramaPrefix mIrama]
    suffix = filter (/= "")
        [ maybe "" encodeChord block.blockChord
        , maybe "" (Text.singleton . T.pcChar . T.pitchPc) block.blockSeleh
        ]
    seleh = Text.singleton . T.pcChar <$> T.seleh block.blockGatra

abbreviate :: T.Name -> T.Name
abbreviate name = fromMaybe name $ fromMaybe Nothing $
    Map.lookup name Check.standardNames

encodeChord :: T.Chord -> Text
encodeChord = \case
    T.Kempyung -> "kp"
    T.Gembyang -> "gb"

{- | If two blocks have the same name, it's ok if they have the same notes.
    If they have different notes, then disambiguate with the balungan and then
    with an index number.

    Blocks with identical notes are grouped first, and each group gets one
    name, so they always wind up with the same name, and refer to the same
    block.  See 'definitions'.
-}
disambiguateNames :: [(meta, Block)] -> [(meta, Block)]
disambiguateNames blocks = zipWith get [0..] blocks
    where
    get i (meta, block) = (meta, Map.findWithDefault block i byIndex)
    -- I have to keep the Block order the same, so do imperative update by
    -- index.
    byIndex :: Map Int Block
    byIndex = Map.fromList $ concatMap disambiguate $
        Lists.groupSort (T.blockNames . snd) $
        -- Empty blocks have been resolved, or are 'Check.specialNames'.
        filter (not . null . T.blockTracks . snd) $
        zip [0 :: Int ..] (map snd blocks)
    disambiguate named = concat $ case groups of
        [_] -> map NonEmpty.toList groups
        _ -> zipWith (\s -> map (second (append s)) . NonEmpty.toList)
            (suffixes groups) groups
        where groups = Lists.groupStable (T.blockTracks . snd) named
    -- Suffix with the balungan, and if that's not unique, also an index.
    suffixes groups = snd $ List.mapAccumL next Map.empty gatras
        where
        gatras = map (simpleGatra . T.blockGatra . snd . NonEmpty.head) groups
        counts = Map.fromListWith (+) [(g, 1 :: Int) | g <- gatras]
        next seen g =
            ( Map.insert g n seen
            , g : [indexSuffix n | Map.findWithDefault 0 g counts > 1]
            )
            where n = Map.findWithDefault 0 g seen + 1
    append suffix block = block { T.blockNames = T.blockNames block ++ suffix }
    indexSuffix n = Text.singleton $ toEnum $ fromEnum 'a' + n - 1

simpleGatra :: T.Gatra T.Pitch -> Text
simpleGatra = mconcatMap fmt . T.gatraNotes
    where
    fmt (T.BNote p _) = case p of
        Just (T.Pitch _ pc) -> Text.singleton (T.pcChar pc)
        Nothing -> "x" -- "." is already the block separator

convertBlock :: Block.SourceKey -> (Check.Meta, Block) -> ConvertedBlock
convertBlock key (meta, block) = ConvertedBlock
    { blockName = toName (T.blockNames block)
    , blockKey = key
    , blockTracks = map (convertTrack meta) $
        zip hands (reverse (T.blockTracks block))
        -- Reverse tracks for same reason as tscore: when writing left to
        -- right, right hand goes above.  When top to bottom, right hand goes
        -- to the right.
    , blockDuration = blockLength block
    }
    where
    hands
        | length (T.blockTracks block) == 2 = [Just "l", Just "r"]
        | otherwise = repeat Nothing

blockCompleteName :: T.Block pitch tracks -> Text
blockCompleteName block = Text.unwords $ filter (/="") $
    toName block.blockNames :
        [ maybe "" T.showChord block.blockChord
        , maybe "" (Text.singleton . T.pcChar . T.pitchPc) block.blockSeleh
        ]

toName :: [T.Name] -> Text
toName = Text.intercalate "-"

convertTrack :: Check.Meta -> (Maybe Text, [Check.Event])
    -> (Convert.Track, [Convert.Track])
convertTrack meta (mbHand, events) =
    ( Convert.Track
        { trackTitle = ">" <> instrumentName inst
            <> maybe "" (" | hand="<>)  mbHand
        , trackEvents = notes
        }
    , (:[]) $ Convert.Track
        { trackTitle = "*" -- pitch
        , trackEvents = pitches
        }
    )
    where
    (notes, pitches) = unzip $ map (toEvents inst) $
        inferDurations inst meta.mIrama events
    inst = meta.mInstrument

-- | The written duration of a note is just until the next note, but how long
-- it actually rings depends on the instrument's technique.
--
-- Gender panerus damps each note after one note at the irama's density.
-- That doesn't depend on what follows, so it also applies to a final note,
-- which otherwise has 0 duration, see 'toplevelTitle'.
inferDurations :: T.Instrument -> T.Irama -> [Check.Event] -> [Check.Event]
inferDurations inst irama = case inst of
    T.GenderPanerus -> map (second panerusDur)
    _ -> map (uncurry getDur) . Lists.zipNexts
    where
    panerusDur :: T.Note T.Pitch T.Time -> T.Note T.Pitch T.Time
    panerusDur = modify (const stepDur)
    getDur (t, note) [] = (t, modify (const 0) note)
    getDur n _ = n
    modify f note = note { T.noteDuration = f note.noteDuration }
    -- A gatra is 4t, see 'gatraDuration'.
    stepDur = 4 / fromIntegral
        (Check.iramaLaku irama * 4 * Check.instrumentMultiplier inst)

toEvents :: T.Instrument -> (T.Time, T.Note T.Pitch T.Time)
    -> (Event.Event, Event.Event)
toEvents inst (start, note) =
    ( Event.event
        (trackTime start)
        (if undamped inst || note.noteZeroDuration
            then 0
            else trackTime (T.noteDuration note))
        -- If it's always zero dur, I need the / to disambiguate.
        (if undamped inst && T.noteZeroDuration note then "/" else "")
    , Event.event (trackTime start) 0 (convertPitch (T.notePitch note))
    )

undamped :: T.Instrument -> Bool
undamped = (`elem` [T.Gambang, T.Siter])

convertPitch :: T.Pitch -> Text
convertPitch (T.Pitch oct pc) = showt oct <> Text.singleton (T.pcChar pc)

trackTime :: T.Time -> TrackTime
trackTime = realToFrac

iramaPrefix :: T.Irama -> Text
iramaPrefix = \case
    T.Lancar -> "l"
    T.Tanggung -> "t"
    T.Dadi -> "d"
    T.Wiled -> "w"
    T.Rangkep -> "r"

instrumentName :: T.Instrument -> Text
instrumentName = \case
    T.Gambang -> "gam"
    T.GenderBarung -> "gb"
    T.GenderPanerus -> "gp"
    T.Siter -> "si"
