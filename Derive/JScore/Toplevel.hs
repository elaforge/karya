-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

{-# LANGUAGE OverloadedRecordDot #-}
module Derive.JScore.Toplevel (
    generate
    , Instrument(..)
    , instrumentName
    -- * util
    , convertPitch
    , toName
    , blockDuration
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
data Instrument = Balungan | Gong | Kenong
    deriving (Eq, Show, Enum, Bounded)

-- | Like 'T.instrumentName', should correspond to standard instrument
-- allocation.
instrumentName :: Instrument -> Text
instrumentName = \case
    Balungan -> "balungan"
    Gong -> "gong"
    Kenong -> "kenong"

-- | The balungan has been checked against the instruments by
-- 'Check.forIntegrate', so it can be trusted to line up with them.  Only
-- include the given instruments.
generate :: [Instrument] -> [(Maybe T.Section, [T.Gatra T.Pitch])]
    -> [(Check.Meta, Block)] -> (Convert.Tracks, T.Time)
generate insts balungan sectionBlocks =
    ( filter (not . isEmpty) $
        [ track
        | (inst, track) <-
            [ (Balungan, balunganTrack balunganGatras)
            , (Gong, gongTrack balunganGatras)
            , (Kenong, kenongTrack end balunganGatras)
            ]
        , inst `elem` insts
        ] ++
        [ (instTrack inst (addTimes blockDuration padding blocks), [])
        | ((inst, blocks), padding) <- zip byInst (map (maxBukoDur -) bukoDurs)
        ]
    , end
    )
    where
    isEmpty = null . Convert.trackEvents . fst
    balunganGatras = addTimes gatraDuration (maxBukoDur - balunganBukoDur) $
        concatMap snd balungan
    end = maybe 0 (\(t, g) -> t + gatraDuration g) (Lists.last balunganGatras)
    -- Bukos can be different durations, so figure out how much to add to the
    -- beginning of each track to line it up.
    bukoDurs = map (Num.sum . map blockDuration . takeWhile isBuko . snd) byInst
    balunganBukoDur = Num.sum $ map gatraDuration balunganBuko
    balunganBuko = concatMap snd $
        takeWhile ((== Just Check.bukoName) . fst) balungan
    maxBukoDur = maximum $ balunganBukoDur : bukoDurs
    byInst = map (second (map snd . Check.playOrder balungan)) $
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

-- TODO only this one uses Sections because it puts in comments
-- Pass as a separate Map T.Time Section?

-- | The balungan as a note track and its pitch track.
balunganTrack :: [Gatra] -> (Convert.Track, [Convert.Track])
balunganTrack gatras =
    ( Convert.Track
        { trackTitle = ">" <> instrumentName Balungan
        , trackEvents = map note (Lists.zipNext notes)
        }
    , (:[]) $ Convert.Track
        { trackTitle = "*"
        , trackEvents = map pitch notes
        }
    )
    where
    notes = concatMap gatraNotes gatras
    gatraNotes (start, gatra) =
        [ (t, p)
        | (t, T.BNote (Just p) _)
            <- zip (Lists.range_ (start + 1) 1) (T.gatraNotes gatra)
        ]
    -- Perhaps sections should be different sub-blocks, but for now I'll
    -- just put them in comments.  Each note lasts until the next, and the
    -- last is at the end of the block.
    note ((t, _), next) = Event.event
        (trackTime t) (maybe 0 (\(nt, _) -> trackTime (nt - t)) next)
        ""
    pitch (t, p) = Event.event (trackTime t) 0 $
        convertPitch (T.addOct balunganOctave p)

-- balunganTrack :: [(T.Time, T.Gatra T.Pitch)]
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
-- balungan's pitch in octave 3.  If the note is a rest, it's the previous
-- pitch.  Each lasts until the next one, or the end of the block.
kenongTrack :: T.Time -> [Gatra] -> (Convert.Track, [Convert.Track])
kenongTrack end gatras =
    ( Convert.Track
        { trackTitle = ">" <> instrumentName Kenong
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
annotatedNotes :: [(T.Time, T.Gatra T.Pitch)] -> [(T.Time, T.BNote T.Pitch)]
annotatedNotes gatras =
    [ (t, note)
    | (start, gatra) <- gatras
    , (t, note) <- zip (Lists.range_ (start + 1) 1) (T.gatraNotes gatra)
    ]

-- | Absolute octave of the balungan's center octave, like
-- 'Check.instrumentOctave'.  TODO it should be without octave, and
-- let balungan instruments wrap?
balunganOctave :: T.Octave
balunganOctave = 3

-- * util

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
