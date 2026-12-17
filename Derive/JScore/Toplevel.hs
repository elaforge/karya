-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

{-# LANGUAGE CPP #-}
module Derive.JScore.Toplevel (
    generate
    , Instrument(..)
    , instrumentName
    -- * util
    , convertPitch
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


type Block = T.Block T.Pitch [[(T.Time, T.Note T.Pitch T.Time)]]

type Gatra = (T.Time, T.Gatra T.Pitch)

-- | Like T.Instrument, except they don't have separate parts, and are entirely
-- generated here.
data Instrument = Balungan | Gong | Kenong | Peking
    deriving (Eq, Show, Enum, Bounded)

-- | Like 'T.instrumentName', should correspond to standard instrument
-- allocation.
instrumentName :: Instrument -> Text
instrumentName = \case
    Balungan -> "balungan"
    Gong -> "gong"
    Kenong -> "kenong"
    Peking -> "peking"

instrumentOctave :: Instrument -> T.Octave
instrumentOctave = \case
    Balungan -> 3
    Gong -> 0
    Kenong -> 3
    Peking -> 5

-- | The balungan has been checked against the instruments by
-- 'Check.forIntegrate', so it can be trusted to line up with them.  Only
-- include the given instruments.
generate :: [Instrument] -> [(Maybe T.Section, [T.Gatra T.Pitch])]
    -> [(Check.Meta, Block)] -> (Convert.Tracks, T.Time)
generate insts balungan sectionBlocks =
    ( filter (not . isEmpty) $
        [ track
        | (inst, track) <-
            [ (Balungan, balunganTrack end balunganGatras)
            , (Gong, gongTrack balunganGatras)
            , (Kenong, kenongTrack end balunganGatras)
            , (Peking, pekingTrack end $
                zip metas (drop (length balunganBuko) balunganGatras))
            ]
        , inst `elem` insts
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
    -- The Meta of each balungan gatra after the buko, from the first
    -- instrument.  After the buko each block is one gatra, so they line up,
    -- and continue with the last one if the balungan is longer.
    metas = case byInst of
        (_, metaBlocks) : _
            | blockMetas@(_ : _) <-
                map fst $ dropWhile (isBuko . snd) metaBlocks ->
                    blockMetas ++ repeat (List.last blockMetas)
        _ -> []
    balunganGatras = addTimes gatraDuration (maxBukoDur - balunganBukoDur) $
        concatMap snd balungan
    end = maybe 0 (\(t, g) -> t + gatraDuration g) (Lists.last balunganGatras)
    -- Bukos can be different durations, so figure out how much to add to the
    -- beginning of each track to line it up.
    bukoDurs = map
        (Num.sum . map blockDuration . takeWhile isBuko . map snd . snd)
        byInst
    balunganBukoDur = Num.sum $ map gatraDuration balunganBuko
    balunganBuko = concatMap snd $
        takeWhile ((== Just Check.bukoName) . fst) balungan
    maxBukoDur = maximum $ balunganBukoDur : bukoDurs
    byInst = map (second (Check.playOrder balungan)) $
        Lists.keyedGroupSort (Check.mInstrument . fst) sectionBlocks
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

addTimes :: Num t => (a -> t) -> t -> [a] -> [(t, a)]
addTimes durOf start xs = zip (scanl (+) start (map durOf xs)) xs

-- * instruments

-- | The balungan as a note track and its pitch track.
balunganTrack :: T.Time -> [Gatra] -> (Convert.Track, [Convert.Track])
balunganTrack end gatras = noteTrack Balungan end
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
kenongTrack end gatras = noteTrack Kenong end $ Maybe.catMaybes $ snd $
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

{- | Peking patterns, if balungan gatra is ABCD:
    lancar: ABCD
    tanggung: AABBCCDD
    dadi: AABBAABBCCDDCCDD
    wiled: AABBaaBBCCDDccDD
    where 'a' and 'c' are the neighbors on the other side of B and D, so e.g.
    6532 -> 6655335533221122

    rangkep: double wiled, so 66556655335533553322332211221122

    When choosing neighbors, try to not repeat pitches.
    3231 => 66335533 33221122 22335533 33116611
    ABCD =>   AA  AA   BB  BB   CC  CC   DD  DD

    A rest is the previous pitch, as in 'kenongTrack'.  A gatra with a rest
    before any pitch has nothing to sustain, so it's skipped.

    On gantung notes, where the pitches remain the same, alternate with a
    neighbor, so e.g. 33.. could be 22332233 in tanggung.

    This is generated here rather than with a tracklang call because it needs
    the whole gatra.
-}
pekingTrack :: T.Time -> [(Check.Meta, Gatra)]
    -> (Convert.Track, [Convert.Track])
pekingTrack end =
    noteTrack Peking end . concat . snd . List.mapAccumL gatraNotes Nothing
    where
    gatraNotes prev (meta, (start, gatra)) =
        ( List.last mbPitches
        , zip (Lists.range_ (start + step) step) notes
        )
        where
        mbPitches = drop 1 $ scanl (\p (T.BNote mbPitch _) -> mbPitch <|> p)
            prev (T.gatraNotes gatra)
        -- Drop a gatra with any Nothing.  This means a leading .3.2 will
        -- be totally dropped.  Should be fine, I think we don't get those?
        notes = maybe [] (pekingPattern meta.mLaras meta.mIrama) $
            sequence mbPitches
        step = gatraDuration gatra / fromIntegral (length notes)

pekingPattern :: T.Laras -> T.Irama -> [T.Pitch] -> [T.Pitch]
pekingPattern laras irama abcd = case abcd of
    [a, b, c, d] -> case irama of
        T.Lancar -> [a, b, c, d]
        T.Tanggung -> twice [a, b, c, d]
        T.Dadi -> twice [a, b] ++ twice [a, b] ++ twice [c, d] ++ twice [c, d]
        T.Wiled -> wiled a b c d
        -- TODO I think not actually, they are fancier.
        T.Rangkep -> concatMap (concat . replicate 2) $
            Lists.chunked 4 (wiled a b c d)
    _ -> []
    where
    wiled a b c d = concat
        [ twice [a, b]
        , twice [other a b, b]
        , twice [c, d]
        , twice [other c d, d]
        ]
    twice = concatMap (replicate 2)
    -- The neighbor of n on the other side from p.
    other p n = case compare p n of
        GT -> T.addPc laras (-1) n
        LT -> T.addPc laras 1 n
        EQ -> p

-- * util

-- | A note track and its pitch track, with pitches relative to the
-- 'instrumentOctave'.  Each note lasts until the next, and the last until the
-- end of the block.
noteTrack :: Instrument -> T.Time -> [(T.Time, T.Pitch)]
    -> (Convert.Track, [Convert.Track])
noteTrack inst end notes =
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

toName :: [T.Name] -> Text
toName = Text.intercalate "-"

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

-- | Each balungan note is 1t, so a gatra is 4t.
gatraDuration :: T.Gatra pitch -> T.Time
gatraDuration = fromIntegral . length . T.gatraNotes

blockGatraDuration :: T.Block pitch tracks -> T.Time
blockGatraDuration = gatraDuration . T.blockGatra

trackTime :: T.Time -> TrackTime
trackTime = realToFrac
