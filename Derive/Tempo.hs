-- Copyright 2013 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

{-# LANGUAGE CPP #-}
-- | Functions to handle tempo tracks.
module Derive.Tempo (
    withTempo, withAbsolute, withHybrid
#ifdef TESTING
    , tempoToWarp
#endif
) where
import qualified Util.Segment as Segment

import qualified Ui.ScoreTime as ScoreTime
import qualified Derive.Derive as Derive
import qualified Derive.Deriver.Internal as Internal
import qualified Derive.Warp as Warp

import qualified Perform.RealTime as RealTime
import qualified Perform.Signal as Signal
import Global
import Types


-- * normal

-- | Warp a deriver with a tempo signal.
--
-- Tempo is the tempo signal, which is the standard musical definition of
-- tempo: trackpos over time.  Warp is the time warping that the tempo
-- implies, which is the integral of (1/tempo).
withTempo :: Monoid a => Bool -- ^ If this tempo track is the toplevel track,
    -- i.e. controls all other tracks in this block, then I noramlize to the
    -- block duration.  See comment below.
    -> Maybe (ScoreTime, ScoreTime)
    -- ^ block start and end, used to normalize block duration to 0--1.  If
    -- Nothing, don't normalize.
    -> Maybe TrackId
    -- ^ Needed to record this track in TrackWarps.  It's optional because if
    -- there's no explicit tempo track there's an implicit tempo around the
    -- whole block, but the implicit one doesn't have a track of course.
    -> Signal.Tempo -> Derive.Deriver a -> Derive.Deriver a
withTempo toplevel range maybeTrackId signal deriver = do
    when (Signal.zeroOrBelow signal) $
        Derive.throw "tempo signal crosses zero"
    let warp = tempoToWarp signal
    stretchTo1 <- getStretchTo1 range $ \(start, end) -> do
        let realStart = Warp.warp warp start
            realEnd = Warp.warp warp end
            realDur = realEnd - realStart
        -- This is tricky.  I want nested tempo tracks to be equivalent to
        -- nested blocks, so it would be as if the score starting at the tempo
        -- track below were in its own block.  However, in that case there
        -- would have to be an intervening block call event, and its duration
        -- would be the duration of the current block, which would insert an
        -- extra stretch by block duration.  So I simulate that by inserting
        -- the stretch here if this isn't the toplevel tempo track.
        --
        -- Otherwise, I would have to get the really realDur by looking it up
        -- in the warp of the parent tempo track, which is not the same as the
        -- global warp, so I'd have to store that somewhere, and it seems a lot
        -- more complicated.
        let stretch = 1 / RealTime.toScore realDur
                * if toplevel then 1 else end - start
        place <- requireNonzero (end - start) realDur $
            Derive.stretch stretch . Derive.at (- RealTime.toScore realStart)
        pure (place, realDur)
    stretchTo1 $ Internal.warp warp $ do
        Internal.addNewTrackWarp maybeTrackId
        deriver

tempoToWarp :: Signal.Tempo -> Warp.Warp
tempoToWarp sig
    -- Optimize for a constant (or missing) tempo.
    -- Tempo tracks have to start at x=0, since they are integrated.
    | Just y <- Signal.constantValFrom 0 sig =
        Warp.stretch (ScoreTime.fromDouble $ 1 / y) Warp.identity
    | otherwise = Warp.fromSignal warpSig
    where
    warpSig = Signal.integrateInverse sig

requireNonzero :: ScoreTime -> RealTime -> (a -> a) -> Derive.Deriver (a -> a)
requireNonzero blockDur realDur ok
    | blockDur == 0 = pure id
    | realDur == 0 = Derive.throw $
        "real time of block with dur " <> showt blockDur <> " was zero"
    | otherwise = pure ok

{- | If a tempo track is the block's topmost, it needs to do some special
    stretching to normalize to a length of 1, regardless of the tempo.  This is
    so that when the calling block stretches it to the duration of the event it
    winds up being the right length.  This is skipped for the top level block
    or all pieces would last exactly 1 second.  This is another reason every
    block must have a 'withTempo' at the top.

    The normalization feature relies on every block having a tempo track as its
    top-level track.  'Derive.Call.BlockUtil.noteDeriver' establishes this
    invariant.

    This only needs to apply to the top tempo track, but actually applies to
    all of them.  The subsequent applications should have no effect because
    the duration is already normalized to 1.  This is just because it seems a
    little complicated to get a flag in here about whether the track is the
    top one.

    'Derive.Call.Block.dBlock' might seem like a better place to normalize the
    duration, but it doesn't have the local warp yet.

    TODO relying on the stack seems a little implicit, would it be better to
    have an explicit flag?
-}
getStretchTo1 :: Monoid a => Maybe (ScoreTime, ScoreTime)
    -> ((ScoreTime, ScoreTime)
        -> Derive.Deriver (Derive.Deriver a -> Derive.Deriver a, RealTime))
    -- ^ Take the block range, and return a transformer to properly place the
    -- block, and the RealTime duration of the block.
    -> Derive.Deriver (Derive.Deriver a -> Derive.Deriver a)
getStretchTo1 Nothing _ = pure id
getStretchTo1 (Just range) compute =
    ifM Internal.isRootBlock (pure id) $ do
        (transform, dur) <- compute range
        Derive.getMode >>= \mode -> case mode of
            Derive.RealDurationQuery -> do
                setRealDuration dur
                pure $ const $ pure mempty
            _ -> pure transform

setRealDuration :: RealTime -> Derive.Deriver ()
setRealDuration dur = Internal.modifyCollect $ \collect ->
    collect { Derive.collectRealDuration = Derive.CallDuration dur }


-- * absolute

-- | Warp the deriver to have the given tempo like 'withTempo', but override
-- the existing warp instead of composing with it.
--
-- This can be used to isolate the tempo from any tempo effects that may be
-- going on.
withAbsolute :: Monoid a => Bool -> Maybe (ScoreTime, ScoreTime)
    -> Maybe TrackId -> Signal.Tempo -> Derive.Deriver a -> Derive.Deriver a
withAbsolute toplevel range maybeTrackId signal deriver = do
    unless toplevel $ Derive.throw
        "nested absolute tracks not supported yet, use 'with_tempo' as a model"
    let warp = tempoToWarp signal
    place <- getStretchTo1 range $ \(blockStart, blockEnd) -> do
        start <- RealTime.toScore <$> Derive.real (0 :: ScoreTime)
        end <- RealTime.toScore <$> Derive.real (1 :: ScoreTime)
        let realEnd = Warp.warp warp blockEnd
        let realDur = realEnd - Warp.warp warp blockStart
        place <- requireNonzero (blockEnd - blockStart) realDur $
            Internal.place start ((end - start) / RealTime.toScore realDur)
        pure (place, realDur)
    Internal.inRealTime $ place $ Internal.warp warp $ do
        Internal.addNewTrackWarp maybeTrackId
        deriver

-- * hybrid

-- | This is like 'withTempo', but zero tempo segments are played in absolute
-- time.  That is, they won't stretch along with the non-zero segments.  This
-- means the output will always be at least as long as the absolute sections,
-- so a block call may extend past the end of its event.
withHybrid :: Monoid a => Bool -> Maybe (ScoreTime, ScoreTime)
    -> Maybe TrackId -> Signal.Tempo -> Derive.Deriver a -> Derive.Deriver a
withHybrid toplevel range maybeTrackId signal deriver = do
    unless toplevel $ Derive.throw
        "nested hybrid tracks not supported yet, use 'withTempo' as a model"
    whenJust (checkHybrid signal) Derive.throw
    -- The special treatment of zero segments only works once: after that
    -- it's a normal warp and stretches like any other warp.  So I can't
    -- normalize to 0--1 expecting the caller to stretch it into place, as
    -- 'withTempo' does.  Instead, I derive in real time, and stretch only the
    -- non-zero segments so the block fills its event.
    isRoot <- Internal.isRootBlock
    stretch <- case range of
        Just (blockStart, blockEnd) | not isRoot -> do
            start <- Derive.real (0 :: ScoreTime)
            end <- Derive.real (1 :: ScoreTime)
            pure $ hybridStretch signal blockStart blockEnd (end - start)
        _ -> pure 1
    let warp = hybridToWarp stretch signal
    place <- getStretchTo1 range $ \(blockStart, blockEnd) -> do
        start <- Derive.real (0 :: ScoreTime)
        let realStart = Warp.warp warp blockStart
            realDur = Warp.warp warp blockEnd - realStart
        place <- requireNonzero (blockEnd - blockStart) realDur $
            Internal.inRealTime
                . Internal.place (RealTime.toScore (start - realStart)) 1
        pure (place, realDur)
    place $ Internal.warp warp $ do
        Internal.addNewTrackWarp maybeTrackId
        deriver

-- | Zero tempo is only allowed in flat segments, since a ramp to or from zero
-- would take infinite time.
checkHybrid :: Signal.Tempo -> Maybe Text
checkHybrid signal = case Signal.head signal of
    Just (x, _) | x <= 0 -> case filter bad (Signal.toSegments signal) of
        [] -> Nothing
        seg : _ -> Just $
            "hybrid tempo can only be zero in flat segments: " <> pretty seg
    _ -> Just "tempo signal must start at 0"
    where
    bad (Segment.Segment _ y1 _ y2) =
        y1 < 0 || y2 < 0 || (y1 == 0) /= (y2 == 0)

-- | How much to stretch the non-zero tempo segments so the block takes
-- @dur@.  Zero segments take their ScoreTime duration as seconds, and the
-- non-zero segments get what's left.
hybridStretch :: Signal.Tempo -> ScoreTime -> ScoreTime -> RealTime -> Double
hybridStretch signal blockStart blockEnd dur
    | normal == 0 = 1
    -- If the absolute time is greater than the time allotted, the non-zero
    -- segments become infinitely fast.  Infinitely fast is not very musically
    -- interesting, so I limit to very fast.
    -- TODO This should be configurable.
    | otherwise = max 0.001 $ (RealTime.toSeconds dur - absolute) / normal
    where
    absolute = duration $ \y -> if y == 0 then 1 else 0
    normal = duration $ \y -> if y == 0 then 0 else 1 / y
    -- This must integrate the same way as 'hybridToWarp' so the block comes
    -- out to exactly @dur@.
    duration rate = Signal.at warp (RealTime.fromScore blockEnd)
        - Signal.at warp (RealTime.fromScore blockStart)
        where
        warp = Signal.integrate $ Signal.mapY Signal.tempoSrate rate signal

-- | Like 'tempoToWarp', but zero tempo segments go at 1:1, and non-zero ones
-- are stretched by the given factor.
hybridToWarp :: Double -> Signal.Tempo -> Warp.Warp
hybridToWarp stretch signal
    | Just y <- Signal.constantValFrom 0 signal =
        Warp.stretch (ScoreTime.fromDouble (rate y)) Warp.identity
    | otherwise = Warp.fromSignal $ Signal.integrate $
        Signal.mapY Signal.tempoSrate rate signal
    where rate y = if y == 0 then 1 else stretch / y
