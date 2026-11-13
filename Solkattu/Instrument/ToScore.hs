-- Copyright 2017 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

-- | Functions to convert instrument-specific strokes to karya score.
module Solkattu.Instrument.ToScore where
import qualified Derive.Expr as Expr
import qualified Derive.ShowVal as ShowVal
import qualified Solkattu.Realize as Realize
import qualified Solkattu.S as S
import qualified Solkattu.Solkattu as Solkattu
import qualified Solkattu.Tala as Tala

import           Global


-- * ToScore

-- | Convert instrument-specific strokes into tracks.  This is a simple
-- intermediate data structure to bridge the solkattu types and the karya
-- types.
type ToScore stroke = [[Note stroke]] -> ([Event], [(Text, [Event])])
    -- ^ (noteEvents, [(control, controlEvents)]).  A control named "*"
    -- becomes a pitch track.

type Note stroke = (S.Duration, Realize.Note stroke)

-- TODO should be TrackTime, since these are absolute positions, not Durations.
type Event = (S.Duration, S.Duration, Text)

fromStrokes :: ToScore stroke
    -> Tala.Akshara
    -> [[S.Flat g (Realize.Note stroke)]]
    -> ([Event], [(Text, [Event])])
fromStrokes toScore avartanam =
    toScore . map (cancelFinalStroke avartanam . S.flattenedNotes
        . S.withDurations)

-- Set the final stroke to 0 duration if it falls on sam.  This is the audio
-- equivalent of Format.formatFinalAvartanam.
--
-- If there's a stroke on the next sam, the 0 dur one will be dropped.
cancelFinalStroke :: Tala.Akshara -> [Note stroke] -> [Note stroke]
cancelFinalStroke avartanam notes =
    reverse $ map snd $ cancel $ reverse $ zip starts notes
    where
    -- I need the absolute position to know if it's a multiple of avartanam
    cancel ns = case dropWhile (not . isNote . snd . snd) ns of
        (start, (_, note@(Realize.Note {}))) : tl
            | onSam start -> (start, (0, note)) : tl
            | otherwise -> ns
        _ -> ns
    onSam start = case properFraction start of
        (i, f) | avartanam > 0 && f == 0 -> i `mod` avartanam == 0
        _ -> False
    starts = scanl (+) 0 (map fst notes)
    isNote = \case
        Realize.Note {} -> True
        _ -> False

-- | A standard ToScore for simple percussion, with 0 duration and no control
-- tracks.
toScore :: Expr.ToExpr (Realize.Stroke stroke) => ToScore stroke
toScore sections = (events, [])
    where
    events = do
        (start, dur, note) <- zip3 starts durs notes
        Just expr <- [toExpr note]
        let d = if S.hasSustain note then dur else 0
        pure (start, d, ShowVal.showVal expr)
    starts = scanl (+) 0 durs
    (durs, notes) = unzip $ concat $ sections

toExpr :: Expr.ToExpr (Realize.Stroke stroke) => Realize.Note stroke
    -> Maybe (Expr.Expr Expr.MiniVal)
toExpr s = case s of
    Realize.Note stroke -> Just $ Expr.toExpr stroke
    Realize.Abstract meta -> Just $ Expr.generator $ metaExpr meta
    Realize.Space Solkattu.Rest -> Nothing
    Realize.Space Solkattu.Offset -> Nothing
    Realize.Alignment {} -> Nothing

metaExpr :: Solkattu.Meta -> Expr.Call Expr.MiniVal
metaExpr (Solkattu.Meta matras name gtype) =
    Expr.call call $ case gtype of
        Solkattu.GSarva -> []
        _ -> case matras of
            Nothing -> []
            Just matras -> [Expr.toVal matras]

    where
    call = Expr.Symbol $ fromMaybe (Realize.typeName gtype) name
