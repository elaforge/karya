-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

{-# LANGUAGE OverloadedRecordDot #-}
module Derive.JScore.Toplevel (
    generate
    -- * util
    , convertPitch
    , toName
    , blockLength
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

-- | Like T.Instrument, except they don't have separate parts, and are entirely
-- generated here.
data Part = Balungan | Gong | Kenong

-- | Like 'T.instrumentName', should correspond to standard instrument
-- allocation.
partName :: Part -> Text
partName = \case
    Balungan -> "balungan"
    Gong -> "gong"
    Kenong -> "kenong"

-- | The balungan has been checked against the instruments by
-- 'Check.forIntegrate', so it can be trusted to line up with them.
generate :: [(Maybe T.Section, [T.Gatra T.Pitch])]
    -> [(Check.Meta, Block)]
    -> (Convert.Tracks, T.Time)
generate balungan metaBlocks =
    ( balunganTrack gatras
        -- Only if the balungan marks gong or kenong.
        : filter (not . null . Convert.trackEvents . fst)
            [gongTrack gatras, kenongTrack end gatras]
        ++ [(instTrack inst timed, []) | (inst, timed) <- byInst]
    , end
    )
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
    grouped = map (second (map snd . Check.playOrder balungan)) $
        Lists.keyedGroupSort (Check.mInstrument . fst) metaBlocks
    -- Each instrument's blocks follow each other, in the order they're
    -- played.  A buko is optional and has its own length, so each
    -- instrument's buko ends where the longest one does.
    place blocks = zip
        (scanl (+) (start - bukoDur blocks) (map blockLength blocks))
        blocks
    start = maximum (0 : map (bukoDur . snd) grouped)
    bukoDur = Num.sum . map blockLength . takeWhile isBuko
    instTrack inst timed = Convert.Track
        { trackTitle = ">" <> T.instrumentName inst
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

-- * instruments

-- | The balungan as a note track and its pitch track.
balunganTrack :: [(T.Time, (Maybe T.Section, T.Gatra T.Pitch))]
    -> (Convert.Track, [Convert.Track])
balunganTrack gatras =
    ( Convert.Track
        { trackTitle = ">" <> partName Balungan
        , trackEvents = map note (Lists.zipNext notes)
        }
    , (:[]) $ Convert.Track
        { trackTitle = "*"
        , trackEvents = map pitch notes
        }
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
        { trackTitle = ">" <> partName Gong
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
        { trackTitle = ">" <> partName Kenong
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
blockLength :: Block -> T.Time
blockLength block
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
