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
    , convertSource
    -- TESTING
    , ConvertedBlock(..)
) where
import qualified Data.Char as Char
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
import qualified Derive.JScore.Format as Format
import qualified Derive.JScore.Parse as Parse
import qualified Derive.JScore.T as T

import qualified Ui.Block as Block
import qualified Ui.Event as Event
import qualified Ui.Id as Id
import qualified Ui.Meter.Meter as Meter
import qualified Ui.Ruler as Ruler
import qualified Ui.Ui as Ui

import           Global
import           Types


-- * integrate

data ConvertedBlock = ConvertedBlock
    { blockName :: Text
    , blockTracks :: Convert.Tracks
    -- | Duration of the block, for its ruler.  A gatra is 4t, see
    -- 'gatraDuration'.
    , blockDuration :: T.Time
    } deriving (Show, Eq)

type Error = Text

sourceKey :: Block.SourceKey
sourceKey = "jscore"

integrateFile :: (MonadIO m, Ui.M m) => FilePath
    -> m (Either [Text] (Maybe BlockId, [BlockId]))
integrateFile fname = integrate fname =<< liftIO (Text.IO.readFile fname)

integrate :: Ui.M m => FilePath -> Text
    -> m (Either [Text] (Maybe BlockId, [BlockId]))
integrate fname source = case convertSource fname source of
    Left errors -> pure $ Left errors
    Right (toplevel, blocks) -> do
        ns <- Ui.getNamespace
        let toplevelId = Id.makeUnchecked $ Id.id ns toplevelName
        toplevelRid <- toplevelRuler toplevelId $
            ceiling (blockDuration toplevel / 4)
        toplevelBid <- integrateBlock toplevelRid toplevel
        gatraRuler <- getRuler (Id.id ns "gatra") Gong.gatra
        halfGatraRuler <- getRuler (Id.id ns "half-gatra") Gong.halfGatra
        let ruler block
                | blockDuration block < 4 = halfGatraRuler
                | otherwise = gatraRuler
        gatraBids <- mapMaybeM (\b -> integrateBlock (ruler b) b) blocks
        pure $ Right (toplevelBid, gatraBids)

getRuler :: Ui.M m => Id.Id -> Meter.Meter -> m RulerId
getRuler rulerId meter = Ui.lookupRuler (Id.RulerId rulerId) >>= \case
    Just _ -> pure (Id.RulerId rulerId)
    Nothing -> Ui.createRuler rulerId (Ruler.meterRuler meter)

toplevelRuler :: Ui.M m => BlockId -> Int -> m RulerId
toplevelRuler blockId gatras = RulerUtil.replace blockId $ const $ Right $
    Ruler.meterRuler $ Gong.java lines
    where
    lines = ceiling (fromIntegral gatras / 2)
    -- TODO hardcoded 2 gatras / kenong, but it depends on form
    -- I guess there should be %form=ketawang

integrateBlock :: Ui.M m => RulerId -> ConvertedBlock -> m (Maybe BlockId)
integrateBlock rulerId (ConvertedBlock { blockName, blockTracks }) = do
    ns <- Ui.getNamespace
    let blockId = Id.makeUnchecked $ Id.id ns blockName
    Manual.block sourceKey blockId rulerId blockTitle blockTracks
    where
    blockTitle = ""

type Block = T.Block T.Pitch [[(T.Time, T.Note T.Pitch T.Time)]]

convertSource :: FilePath -> Text
    -> Either [Error] (ConvertedBlock, [ConvertedBlock])
convertSource fname code = do
    score <- first (:[]) $ Parse.parseScore code
    let (blocks, errors) = Logger.runId $ Check.forIntegrate score
    unless (null errors) $ Left $ map (T.showError fname code) errors
    blocks <- first (map mkError) $ resolveBlocks blocks
    toplevel <- first ((:[]) . mkError) $ generateToplevel blocks
    pure (toplevel, map convertBlock (uniqueNames blocks))
    where
    mkError (msg, []) = T.showError fname code $ T.Error Nothing msg
    -- Yes this will format weird, and ParseM does support multiple positions,
    -- but not worth it right now.  Why do I have multiple positions?
    mkError (msg, p:ps) = T.showErrors fname code $
        T.Error (Just p) msg : [T.Error (Just p) "" | p <- ps]

-- | Blocks to integrate.  'disambiguateNames' gives blocks with the same name
-- the same notes, so only the first is needed.  Blocks with no notes are
-- 'Check.specialNames', which aren't integrated.
uniqueNames :: [(meta, Block)] -> [(meta, Block)]
uniqueNames = Lists.uniqueOn (T.blockNames . snd)
    . filter (not . null . T.blockTracks . snd)

generateToplevel :: [(Check.Meta, Block)]
    -> Either (Error, [T.Pos]) ConvertedBlock
generateToplevel blocks = do
    gatras <- collectBalungan byInst
    pure $ ConvertedBlock
        { blockName = toplevelName
        , blockTracks = (balunganTrack gatras, [])
            : [(instTrack inst timed, []) | (inst, timed) <- byInst]
        , blockDuration = maybe 0 (\(t, g) -> t + gatraDuration g)
            (Lists.last gatras)
        }
    where
    byInst = map (second place) grouped
    grouped = map (second (map snd)) $
        Lists.keyedGroupSort (Check.mInstrument . fst) blocks
    -- Each instrument's blocks follow each other, but a half gatra is half
    -- as long.  A buko is optional, so instruments without one start after
    -- the longest buko.
    place blocks = zip (scanl (+) (start - bukoDur blocks)
        (map blockGatraDuration blocks)) blocks
    start = maximum (0 : map (bukoDur . snd) grouped)
    bukoDur = Num.sum . map blockGatraDuration
        . takeWhile (isBuko . (.blockNames))
    -- Names have been through 'encodeName', so they have an instrument and
    -- irama prefix, and maybe an inferred chord suffix.
    isBuko = any (`elem` ["buko", "buka"])
    instTrack inst timed = Convert.Track
        { trackTitle = ">" <> instrumentName inst
        , trackEvents =
            [ Event.event
                (trackTime t) (trackTime (blockGatraDuration block))
                (toName (T.blockNames block))
            | (t, block) <- timed
            , case block.blockNames of
                [name] -> name `Set.notMember` Check.specialNames
                _ -> True
            ]
        }

toplevelName :: Text
toplevelName = "score"

-- | Each balungan note is 1t, so a gatra is 4t and a half gatra 2t.
gatraDuration :: T.Gatra pitch -> T.Time
gatraDuration = fromIntegral . length . T.gatraNotes

blockGatraDuration :: T.Block pitch tracks -> T.Time
blockGatraDuration = gatraDuration . T.blockGatra

balunganTrack :: [(T.Time, T.Gatra T.Pitch)] -> Convert.Track
balunganTrack gatras = Convert.Track
    { trackTitle = "-- >"
    , trackEvents =
        [ Event.event (trackTime t) (-0) (Format.formatBalungan n)
        | (start, gatra) <- gatras
        , (t, n) <- zip (Lists.range_ (start + 1) 1) (T.gatraNotes gatra)
        , hasPitch n
        ]
    }
    where hasPitch (T.Balungan n _) = Maybe.isJust n

-- | Merge the balungan of each instrument by time.  Gatras that start at the
-- same time and have the same duration must be the same.  A gatra that
-- starts within a longer one, e.g. the 2nd half of a 'T.Gatra2' with a
-- 'T.Gatra', is covered by it.
collectBalungan :: [(T.Instrument, [(T.Time, Block)])]
    -> Either (Error, [T.Pos]) [(T.Time, T.Gatra T.Pitch)]
collectBalungan byInst =
    dropCovered <$> mapM check (Map.toAscList byStart)
    where
    byStart = Map.fromListWith (flip (++))
        [(t, [block]) | (_, timed) <- byInst, (t, block) <- timed]
    check (start, blocks)
        | all ((== gatra) . T.blockGatra) same = Right (start, gatra)
        | otherwise = Left
            ( "same position in score for different instruments has\
                \ inconsistent gatra:\n"
                <> Text.unwords (map (Format.formatGatra . T.blockGatra) same)
            , map T.blockPos same
            )
        where
        gatra = maybe (error "groups are non-empty") T.blockGatra $
            Lists.maximumOn blockGatraDuration blocks
        same = filter ((== gatraDuration gatra) . blockGatraDuration) blocks
    dropCovered = go 0
        where
        go _ [] = []
        go end ((t, gatra) : gatras)
            | t < end = go end gatras
            | otherwise = (t, gatra) : go (t + gatraDuration gatra) gatras

resolveBlocks :: [(Check.Meta, Block)]
    -> Either [(Error, [T.Pos])] [(Check.Meta, Block)]
resolveBlocks blocks = do
    blocks <- resolveEmptyBlocks $ encodeNames blocks
    blocks <- pure $ disambiguateNames blocks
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

-- TODO this could be like Db.findClosest, except insist on exact matches only?
-- Or is that what this already implements?
resolveEmptyBlocks :: [(meta, Block)]
    -> Either [(Error, [T.Pos])] [(meta, Block)]
resolveEmptyBlocks metaBlocks = mapM (traverse resolve) metaBlocks
    where
    resolve block
        | not (null block.blockTracks) = pure block
        | [name] <- block.blockNames, name `Set.member` Check.specialNames =
            pure block
    resolve block = case find block.blockNames candidateNames of
        [] -> Left $ (:[])
            ( prefix <> "no matches, candidates: " <> Text.unwords close
            , [block.blockPos]
            )
        [(_, other)] -> pure $ block
            { T.blockTracks = other.blockTracks
            , T.blockNames = other.blockNames
            }
        nameBlocks -> Left $ (:[])
            ( prefix <> "multiple candidates: "
                <> Text.unwords (map (toName . fst) nameBlocks)
            , block.blockPos : map ((.blockPos) . snd) nameBlocks
            )
        where
        close = Lists.unique $ map toName $ samePrefix block.blockNames $
            map (.blockNames) candidates
        prefix = toName block.blockNames <> ": "
    candidateNames = Lists.keyOn (.blockNames) candidates
    candidates = filter (not . null . (.blockTracks)) blocks
    blocks = map snd metaBlocks

-- | Search for matching block names.  First by exact match, and then
-- try without pitch, and then without chord.
--
-- TODO search by seleh from balungan.  Rather than encoding in the name,
-- collect into meta, then use that to match and to encode.
-- Later this should also do the DB thing and depend on irama also.
find :: [T.Name] -> [([T.Name], block)] -> [([T.Name], block)]
find names candidates = case filter (not . null) (map matching stages) of
    [] -> []
    matches : _ -> Lists.uniqueOn fst matches
    where
    matching key = filter ((== Just names) . key . fst) candidates
    stages =
        [ Just
        , fmap (\(pref, chord) -> pref ++ [chord]) . splitChord
        , fmap fst . splitChord
        ]
    -- TODO it's awkward to have to invert encodeInferred.
    -- Probably better to use a proper type instead of [T.Name].
    -- But then I probably need another type parameter to Block?
    splitChord ns = case splitAt (length ns - 2) ns of
        (pref, [chord, pitch])
            | chord `elem` ["kp", "gb"] && Text.all Char.isDigit pitch ->
                Just (pref, chord)
        _ -> Nothing

samePrefix :: Eq a => [a] -> [[a]] -> [[a]]
samePrefix names others = go (minimum $ length names : map length others)
    where
    go prefixLen
        | prefixLen <= 0 = others
        | null matches = go (prefixLen - 1)
        | otherwise = matches
        where
        matches = filter ((== take prefixLen names) . take prefixLen) others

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
    suffix = maybe [] encodeInferred block.blockInferred
    seleh = Text.singleton . T.pcChar <$> T.seleh block.blockGatra

encodeInferred :: (T.Chord, T.Pitch) -> [T.Name]
encodeInferred (chord, pitch) = [c, Text.singleton (T.pcChar pitch.pitchPc)]
    where
    c = case chord of
        T.Kempyung -> "kp"
        T.Gembyang -> "gb"

abbreviate :: T.Name -> T.Name
abbreviate name = fromMaybe (abbrInferred name) $
    fromMaybe Nothing $ Map.lookup name Check.standardNames

abbrInferred :: T.Name -> T.Name
abbrInferred = \case
    "kempyung" -> "kp"
    "gembyang" -> "gb"
    a -> a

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
simpleGatra = mconcatMap fmt . T.gatraWritten
    where
    fmt (T.Balungan p _) = case p of
        Just (T.Pitch _ pc) -> Text.singleton (T.pcChar pc)
        Nothing -> "x" -- "." is already the block separator

convertBlock :: (Check.Meta, Block) -> ConvertedBlock
convertBlock (meta, block) = ConvertedBlock
    { blockName = toName (T.blockNames block)
    , blockTracks = map (convertTrack (Check.mInstrument meta)) $
        zip hands (reverse (T.blockTracks block))
        -- Reverse tracks for same reason as tscore: when writing left to
        -- right, right hand goes above.  When top to bottom, right hand goes
        -- to the right.
    , blockDuration = blockGatraDuration block
    }
    where
    hands
        | length (T.blockTracks block) == 2 = [Just "l", Just "r"]
        | otherwise = repeat Nothing

toName :: [Text] -> Text
toName = Text.intercalate "-"

convertTrack :: T.Instrument -> (Maybe Text, [Check.Event])
    -> (Convert.Track, [Convert.Track])
convertTrack inst (mbHand, events) =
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
    where (notes, pitches) = unzip $ map toEvents events

toEvents :: (T.Time, T.Note T.Pitch T.Time) -> (Event.Event, Event.Event)
toEvents (start, note) =
    ( Event.event (trackTime start) (trackTime (T.noteDuration note))
        (if T.noteZeroDuration note then "/" else "")
    , Event.event (trackTime start) 0 (convertPitch (T.notePitch note))
    )

convertPitch :: T.Pitch -> Text
convertPitch (T.Pitch oct pc) = showt oct <> Text.singleton (T.pcChar pc)

trackTime :: T.Time -> TrackTime
trackTime = realToFrac

-- | Wiled and rangkep variants differ only in density, so they can share a
-- prefix, and blocks with differing notes are disambiguated anyway.
iramaPrefix :: T.Irama -> Text
iramaPrefix = \case
    T.Lancar -> "l"
    T.Tanggung -> "t"
    T.Dadi -> "d"
    T.Wiled4 -> "w"
    T.Wiled -> "w"
    T.Rangkep8 -> "r"
    T.Rangkep -> "r"

instrumentName :: T.Instrument -> Text
instrumentName = \case
    T.GenderBarung -> "gb"
    T.GenderPanerus -> "gp"
    T.Siter -> "si"
