-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

{-# LANGUAGE CPP #-}
module Derive.JScore.Toplevel (
    generate
    , Instrument(..)
    , PekingStyle(..)
    , instrumentName
    -- * panerusan instruments
    , instrumentTrack
    -- * util
    , convertPitch
    , blockName
    , toName
    , blockDuration
#ifdef TESTING
    , module Derive.JScore.Toplevel
#endif
) where
import qualified Data.List as List
import qualified Data.Maybe as Maybe
import qualified Data.Set as Set
import qualified Data.Text as Text

import qualified Util.Lists as Lists
import qualified Util.Num as Num
import qualified Cmd.Integrate.Convert as Convert
import qualified Derive.JScore.Check as Check
import qualified Derive.JScore.T as T
import qualified Ui.Event as Event

import           Global
import           Types


-- | Like T.Instrument, except they don't have separate parts, and are entirely
-- generated here.
data Instrument = Balungan | Gong | Kenong | Peking PekingStyle
    deriving (Eq, Ord, Show)

-- | Like 'T.instrumentName', should correspond to standard instrument
-- allocation.
instrumentName :: Instrument -> Text
instrumentName = \case
    Balungan -> "balungan"
    Gong -> "gong"
    Kenong -> "kenong"
    Peking _ -> "peking"

instrumentOctave :: Instrument -> T.Octave
instrumentOctave = \case
    Balungan -> 3
    Gong -> 0
    Kenong -> 3
    Peking _ -> 5

type Score = [(T.Section, T.Irama, Maybe (Int, Int))]
type Track = [(T.Time, T.Note T.Pitch T.Time)]
type Block = T.Block T.Pitch [Track]
type Gatra = (T.Time, T.Gatra T.Pitch)
type Error = Text

-- | The balungan is played the way the longest part plays it, which may play
-- a section more than once, see 'playOrder'.  A part that stops early just
-- has no more blocks.  Blocks with a transition are omitted.  Only include
-- the given instruments.
generate :: [Instrument] -> T.Balungan T.Pitch -> [(Check.Meta, Block)]
    -> (Convert.Tracks, T.Time)
generate insts (T.Balungan balungan) sectionBlocks =
    ( filter (not . isEmpty) $
        [ case inst of
            Balungan -> balunganTrack end balunganGatras
            Gong -> gongTrack balunganGatras
            Kenong -> kenongTrack end balunganGatras
            Peking style -> pekingTrack style end $
                zip (map fst played) (drop (length balunganBuko) balunganGatras)
        | inst <- Lists.uniqueSort insts
        ] ++
        [ ( instTrack inst
            (addTimes blockDuration padding (map snd metaBlocks))
          , []
          )
        | ((inst, metaBlocks), padding)
            <- zip byInst (map (maxBukoDur -) bukoDurs)
        ]
    , end
    )
    where
    isEmpty = null . Convert.trackEvents . fst
    -- The gatras after the buko as played by the longest part.  After the
    -- buko each block is one gatra.
    played = fromMaybe [] $ Lists.maximumOn length
        [ [(meta, block.blockGatra) | (meta, block) <- afterBuko]
        | (_, blocks) <- byInst
        , let afterBuko = dropWhile (isBuko . snd) blocks
        ]
    balunganGatras = addTimes gatraDurationOf (maxBukoDur - balunganBukoDur) $
        balunganBuko ++ if null played
            then concatMap snd balunganRest else map snd played
    end = maybe 0 (\(t, g) -> t + gatraDurationOf g) (Lists.last balunganGatras)
    -- Bukos can be different durations, so figure out how much to add to the
    -- beginning of each track to line it up.
    bukoDurs = map
        (Num.sum . map blockDuration . takeWhile isBuko . map snd . snd)
        byInst
    balunganBukoDur = Num.sum $ map gatraDurationOf balunganBuko
    (balunganBuko, balunganRest) = first (concatMap snd) $
        span ((== Check.bukoName) . fst) balungan
    maxBukoDur = maximum $ balunganBukoDur : bukoDurs
    byInst = map (second (playOrder balungan)) $
        Lists.keyedGroupSort (Check.mInstrument . fst) $
        filter (Maybe.isNothing . (.blockTransition) . snd) sectionBlocks
    instTrack inst startBlocks = Convert.Track
        { trackTitle = ">" <> T.instrumentName inst
        , trackEvents =
            [ Event.event
                (trackTime t)
                (trackTime (blockDuration block))
                (toName (T.blockNames block))
            | (t, block) <- startBlocks
            , case block.blockNames of
                [name] -> name `Set.notMember` Check.specialNames
                _ -> True
            ]
        }

-- | Put an instrument's blocks in the order they're played, see
-- 'sectionPasses'.
playOrder :: [(T.Section, [T.Gatra T.Pitch])]
    -> [(Check.Meta, T.Block pitch tracks)]
    -> [(Check.Meta, T.Block pitch tracks)]
playOrder balungan blocks =
    bukos ++ concatMap play (Lists.keyedGroupAdjacent ((.mSection) . fst) rest)
    where
    (bukos, rest) = span ((Check.bukoName `elem`) . (.blockNames) . snd) blocks
    play (section, blocks) = concat $
        sectionPasses (sectionLength balungan section)
            (Lists.groupAdjacent ((.mIrama) . fst) blocks)
    sectionLength balungan section =
        maximum $ 0 : [length gatras | (s, gatras) <- balungan, s == section]

{- | Each pass through a section of the given length, given the groups of a
    section for each irama, each written from the beginning of the section.

    When the irama changes, the section continues where it was in the new
    irama.  That skips the beginning of the new irama, so once the section is
    done, it's played again from the beginning.  If the previous irama
    already covered the whole of the new one, there's nothing to continue, so
    the new one starts from the beginning.
-}
sectionPasses :: Int -> [[a]] -> [[a]]
sectionPasses len = go []
    where
    go pass = \case
        [] -> [pass | not (null pass)]
        group : rest
            | null pass -> go group rest
            | length pass >= length group -> pass : go group rest
            | length continued == len -> continued : go group rest
            | otherwise -> go continued rest
            where continued = pass ++ drop (length pass) group

addTimes :: Num t => (a -> t) -> t -> [a] -> [(t, a)]
addTimes durOf start xs = zip (scanl (+) start (map durOf xs)) xs

-- * panerusan instruments

instrumentTrack :: Check.Meta -> (Maybe Text, [Check.Event])
    -> (Convert.Track, [Convert.Track])
instrumentTrack meta (mbHand, events) =
    ( Convert.Track
        { trackTitle = ">" <> T.instrumentName inst
            <> maybe "" (" | hand="<>)  mbHand
        , trackEvents = notes
        }
    , (:[]) $ Convert.Track { trackTitle = "*", trackEvents = pitches }
    )
    where
    (notes, pitches) = unzip $ toEvents inst $
        inferDurations meta.mLaras inst meta.mIrama events
    inst = meta.mInstrument

-- | If True, a gender panerus note followed by a neighboring pitch in the same
-- hand rings until that note, see 'inferDurations'.
--
-- This was originally an accident, but I thought it sounds neat, so let's try
-- it.
sustainNeighbors :: Bool
sustainNeighbors = True

-- | The written duration of a note is just until the next note, but how long
-- it actually rings depends on the instrument's technique.
--
-- Gender panerus damps each note after one note at the irama's density.
-- That doesn't depend on what follows, so it also applies to a final note,
-- which otherwise has 0 duration, see 'toplevelTitle'.  If 'sustainNeighbors'
-- is set, a note followed by a pitch one step up or down instead rings until
-- that note.
inferDurations :: T.Laras -> T.Instrument -> T.Irama -> [Check.Event]
    -> [Check.Event]
inferDurations laras inst irama = case inst of
    T.GenderPanerus -> map (uncurry panerusDur) . Lists.zipNexts
    _ -> id
    where
    panerusDur (start, note) nexts =
        (start,) $ modify (const (getDur start note nexts)) note
    getDur start note nexts
        | sustainNeighbors, irama >= T.Wiled, (next, nextNote) : _ <- nexts = if
            | neighbor note.notePitch nextNote.notePitch ->
                max stepDur (next - start)
            | irama >= T.Wiled -> stepDur / 2
        | otherwise = stepDur
    neighbor p n = p /= n
        && T.addPc laras (-1) p <= n && n <= T.addPc laras 1 p
    modify f note = note { T.noteDuration = f note.noteDuration }
    -- A gatra is 4t, see 'gatraDurationOf'.
    stepDur = 4 / fromIntegral
        (Check.iramaLaku irama2 * 4 * Check.instrumentMultiplier inst)
    -- The instrumentMultiplier 2 instruments are written with the same
    -- density in Wiled as Dadi.  They may be given half-gatras or not.
    irama2 = if inst == T.GenderPanerus && irama >= T.Wiled
        then pred irama else irama

toEvents :: T.Instrument -> [Check.Event] -> [(Event.Event, Event.Event)]
toEvents inst = map (toEvent inst)

toEvent :: T.Instrument -> Check.Event -> (Event.Event, Event.Event)
toEvent inst (start, note) =
    ( Event.event (trackTime start) dur text
    , Event.event (trackTime start) 0 $ convertPitch note.notePitch
    )
    where
    dur
        | undamped inst || note.noteZeroDuration = 0
        | otherwise = trackTime (T.noteDuration note)
    -- If it's always zero dur, I need the / to disambiguate.
    text
        | undamped inst && T.noteZeroDuration note = "/"
        -- Sounds dumb, panerus doesn't extend the pitch, also
        -- it should apply to first 2 notes across both hands.
        -- | inst == T.GenderPanerus && idx <= 1 = "? |"
        | otherwise = ""

undamped :: T.Instrument -> Bool
undamped = (`elem` [T.Gambang, T.Siter])

-- * balungan instruments

-- | The balungan as a note track and its pitch track.
balunganTrack :: T.Time -> [Gatra] -> (Convert.Track, [Convert.Track])
balunganTrack end gatras = balunganInstTrack Balungan end
    [ (t, p)
    | (t, T.BNote (Just p) _) <- annotatedNotes gatras
    ]

-- | A zero duration "O" for each balungan note marked as gong.
gongTrack :: [Gatra] -> (Convert.Track, [Convert.Track])
gongTrack gatras =
    ( Convert.Track
        { trackTitle = ">" <> instrumentName Gong
        , trackEvents =
            [ Event.event (trackTime t) 0 "O"
            | (t, T.BNote _ (Just T.Gong)) <- annotatedNotes gatras
            ]
        }
    , []
    )

-- | A note for each balungan note marked as kenong or gong, with the
-- balungan's pitch class in the kenong's octave.  If the note is a rest, it's
-- the previous pitch.
kenongTrack :: T.Time -> [Gatra] -> (Convert.Track, [Convert.Track])
kenongTrack end gatras = balunganInstTrack Kenong end $ Maybe.catMaybes $ snd $
    List.mapAccumL note Nothing (annotatedNotes gatras)
    where
    note prev (t, T.BNote mbPitch annot) = (pc, (t,) . T.Pitch 0 <$> hit)
        where
        pc = (T.pitchPc <$> mbPitch) <|> prev
        hit | Maybe.isJust annot = pc
            | otherwise = Nothing

-- | Each balungan note with its time, at the end of its beat.
annotatedNotes :: [(T.Time, T.Gatra T.Pitch)] -> [(T.Time, T.BNote T.Pitch)]
annotatedNotes gatras =
    [ (t, note)
    | (start, gatra) <- gatras
    , (t, note) <- zip (Lists.range_ (start + 1) 1) (T.gatraNotes gatra)
    ]

-- ** peking

{- | In Yogya style, the peking anticipates the balungan, so each pattern
    ends on its balungan note, e.g. 2321 in tanggung is 22332211.

    In Solo style, each note is one step later, so the peking changes notes
    with the balungan, or after it.  The last note of each gatra moves to the
    first step of the next one, at the next gatra's irama, so on an irama
    change it's played faster or slower than the rest of its pattern.  The
    first step of the first gatra is empty, and the last note of the last
    gatra is dropped.
-}
data PekingStyle = Yogya | Solo
    deriving (Eq, Ord, Show)

pekingTrack :: PekingStyle -> T.Time -> [(Check.Meta, Gatra)]
    -> (Convert.Track, [Convert.Track])
pekingTrack style end =
    balunganInstTrack (Peking style) end . shift . concatMap group
    . Lists.keyedGroupAdjacent (\(meta, _, _) -> (meta.mLaras, meta.mIrama))
    . Maybe.catMaybes . snd . List.mapAccumL fill Nothing
    where
    fill prev (meta, gatra) =
        (List.last mbPitches, (meta, gatra,) <$> sequence mbPitches)
        where
        mbPitches = drop 1 $ scanl (\p (T.BNote mbPitch _) -> mbPitch <|> p)
            prev (T.gatraNotes (snd gatra))
    shift = case style of
        Yogya -> id
        Solo -> \notes -> zip (drop 1 (map fst notes)) (map snd notes)
    -- Gatras with the same laras and irama go to 'pekingPattern' together,
    -- so it can avoid repeats between them.
    group ((laras, irama), gatras) = concat
        [ zip (Lists.range_ (start + step) step) notes
        | ((_, (start, gatra), _), notes)
            <- zip gatras (Lists.chunked perGatra pattern)
        , let step = gatraDurationOf gatra / fromIntegral perGatra
        ]
        where
        pattern = pekingPattern laras irama
            (concatMap (\(_, _, pitches) -> pitches) gatras)
        perGatra = length pattern `div` length gatras

{- | Realize the pitches of whole gatras.  If a gatra's notes are ABCD,
    neighbors are chosen in two separate ways:

    - Repeated pitches, e.g. on gantung notes, are replaced before the
    pattern is applied.  If A is the same as B, or the same as the note
    before it, which is the previous gatra's D, A is replaced by a neighbor
    of B.  That's the one on the other side from C, or above if there is no
    C, unless it repeats the note before, in which case it's the other one.
    C is replaced the same way, where the note before is B, the neighbor is
    of D, and the next note is the next gatra's A.

    - Wiled and rangkep add extra notes 'b' and 'd', where 'b' is the
    neighbor of B on the other side from A, and the same for 'd'.

    All notes except lancar are doubled:

    lancar:     ABCD        (play balungan exactly, gantung and all)
    tanggung:   ABCD        (doubled: AABBCCDD)
    dadi:       ABABCDCD    (doubled, etc.)
    wiled:      ABbBCDdD
    rangkep:    ABABbBbB CDCDdDdD (wiled doubled)

    TODO I think wiled has an implicit nampani, so we actually expect
    .6.5.3.2 and get something like 65353565 23531232.  However, balungan
    doesn't necessarily do that, but it may be elaborating an a "real" balungan
    that is implicit.  In any case, this seems to give good results so let's
    keep it until I learn more.

    TODO I think this is not really how rangkep is done, it's something more
    fancier.
-}
pekingPattern :: T.Laras -> T.Irama -> [T.Pitch] -> [T.Pitch]
pekingPattern laras irama pitches = case irama of
    T.Lancar -> pitches
    T.Tanggung -> concatMap (\(a, b) -> twice [a, b]) halves
    T.Dadi -> concatMap (\(a, b) -> concat $ replicate 2 $ twice [a, b]) halves
    T.Wiled -> concatMap wiled halves
    T.Rangkep ->
        concatMap (concatMap (concat . replicate 2) . Lists.chunked 4 . wiled)
            halves
    where
    wiled (a, b) = twice [a, b] ++ twice [other a b, b]
    twice = concatMap (replicate 2)
    halves = zipWith3 avoidRepeat
        (Nothing : map (Just . snd) written) written
        (map (Just . fst) (drop 1 written) ++ [Nothing])
    written = [(a, b) | [a, b] <- Lists.chunked 2 pitches]
    avoidRepeat prev (a, b) next
        | compare_ a b /= EQ && unrepeated a = (a, b)
        | otherwise = (fromMaybe n1 (List.find unrepeated [n1, n2]), b)
        where
        unrepeated n = maybe True ((/= EQ) . compare_ n) prev
        (n1, n2) = case next of
            Just n | compare_ n b == GT -> (down, up)
            _ -> (up, down)
        up = T.addPc laras 1 b
        down = T.addPc laras (-1) b
    -- The neighbor of n on the other side from p.
    other p n = case compare_ p n of
        GT -> T.addPc laras (-1) n
        LT -> T.addPc laras 1 n
        EQ -> p
    compare_ = compareCircular laras

-- | Compare pitches as on an instrument with only one octave, so the octave
-- is ignored.  A pitch is below another if going up the laras reaches it in
-- fewer steps than going down.  If it's the same either way, it's below.
compareCircular :: T.Laras -> T.Pitch -> T.Pitch -> Ordering
compareCircular laras p n
    | T.pitchPc p == T.pitchPc n = EQ
    | stepsUp p n <= stepsUp n p = LT
    | otherwise = GT
    where
    -- A pitch class not in the laras is never reached, but the laras never
    -- has more than 7.
    stepsUp from to = length $ takeWhile ((/= T.pitchPc to) . T.pitchPc) $
        take 7 $ iterate (T.addPc laras 1) from

-- * util

blockName :: T.Block pitch tracks -> T.Name
blockName block = Text.unwords $ filter (/="") $
    toName block.blockNames :
        [ maybe "" pretty block.blockChord
        , maybe "" (pretty . T.pitchPc) block.blockFinal
        ]

toName :: [T.Name] -> Text
toName = Text.intercalate "-"

-- | A note track and its pitch track, with pitches relative to the
-- 'instrumentOctave'.  Each note lasts until the next, and the last until the
-- end of the block.
balunganInstTrack :: Instrument -> T.Time -> [(T.Time, T.Pitch)]
    -> (Convert.Track, [Convert.Track])
balunganInstTrack inst end notes =
    ( Convert.Track
        { trackTitle = ">" <> instrumentName inst
        , trackEvents =
            [ Event.event (trackTime t) (trackTime (next - t)) ""
            | ((t, _), next) <- zip notes (drop 1 (map fst notes) ++ [end])
            ]
        }
    , (:[]) $ Convert.Track
        { trackTitle = "*"
        , trackEvents = map pitch notes
        }
    )
    where
    pitch (t, p) = Event.event (trackTime t) 0 $ convertPitch (setOct p)
    setOct = case inst of
        Balungan -> T.addOct (instrumentOctave inst)
        _ -> \(T.Pitch _ pc) -> T.Pitch (instrumentOctave inst) pc

convertPitch :: T.Pitch -> Text
convertPitch (T.Pitch oct pc) = showt oct <> Text.singleton (T.pcChar pc)

-- | Names have been through 'encodeName', so they have an instrument and
-- irama prefix.
isBuko :: T.Block pitch tracks -> Bool
isBuko = (Check.bukoName `elem`) . T.blockNames

-- | A block is as long as its gatra, except a buko, which has an arbitrary
-- length.  Since it's end biased, its last note is on its last beat.
-- TODO why not just always sum track durations?
blockDuration :: Block -> T.Time
blockDuration block
    | isBuko block = maximum $
        blockGatraDuration block : map fst (concat (T.blockTracks block))
    | otherwise = blockGatraDuration block

gatraDuration :: T.Time
gatraDuration = 4

-- | Each balungan note is 1t, so a gatra is 4t.
gatraDurationOf :: T.Gatra pitch -> T.Time
gatraDurationOf = fromIntegral . length . T.gatraNotes

blockGatraDuration :: T.Block pitch tracks -> T.Time
blockGatraDuration = gatraDurationOf . T.blockGatra

trackTime :: T.Time -> TrackTime
trackTime = realToFrac
