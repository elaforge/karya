-- Copyright 2017 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

-- | Functions for the 'Warp'.
module Derive.Warp (
    Warp, Linear(..), isLinear, isIdentity, warp, unwarp
    , identity, fromSignal, compose
    , shift, stretch
    , tempoAt
    -- * utils
    , unwarpSignal
) where
import qualified Control.DeepSeq as DeepSeq

import qualified Perform.RealTime as RealTime
import           Perform.RealTime (toScore)
import qualified Perform.Signal as Signal

import qualified Ui.ScoreTime as ScoreTime

import           Global
import           Types


{- | The 'Warp' keeps track of the ScoreTime -> RealTime function, as well
    as its inverse.

    This treats linear warps specially, since they're common and allow some
    optimizations.

    The main transformation is 'compose', but 'shift' and 'stretch' are
    shortcuts for composing with @f(x) = y + shift@ or @f(x) = y * stretch@,
    respectively.

    The confusing thing is that shift and stretch compose with the *input* of
    the function, so @shift n@ is @(`compose` shift n identity)@.  This means
    that @shift 1 . stretch 2@ is actually @(*2) . (+1)@, which makes
    compositions look backwards.  It turns out this is more convenient since
    Deriver level shift and stretch go in left-to-right order since monadic
    effects go left to right:

    > Reader.runReader (Reader.local (+1) . Reader.local (*2) $ Reader.ask) 0

    is 2, not 1.

    There is probably some kind of theory to do with positive position or
    negative position or some such thing, but my tiny brain can't quite get a
    handle on it, so all I can say is that this is the way that makes things
    work out right.
-}
data Warp = WarpFunction Function | WarpLinear Linear

data Function = Function
    { _warp :: ScoreTime -> RealTime
    , _unwarp :: RealTime -> ScoreTime
    -- -- | For debugging.  TODO keep all of them?  Or is it a memory leak?
    -- , _signal :: Signal.Warp
    }

data Linear = Linear { _shift :: RealTime, _stretch :: RealTime }
    deriving (Show)

instance Show Warp where show = prettys
instance Pretty Warp where
    pretty (WarpFunction f) = "((Warp " <> pretty (_warp f 0) <> "--"
        <> pretty (_warp f 1) <> "))"
    pretty (WarpLinear (Linear shift stretch)) =
        "((Warp *" <> pretty stretch <> "+" <> pretty shift <> "))"

-- | I can't really rnf functions, but maybe there will be data in here someday.
instance DeepSeq.NFData Warp where rnf _ = ()

isLinear :: Warp -> Maybe Linear
isLinear (WarpLinear linear) = Just linear
isLinear _ = Nothing

isIdentity :: Warp -> Bool
isIdentity (WarpLinear (Linear shift stretch)) = shift == 0 && stretch == 1
isIdentity _ = False

warp :: Warp -> ScoreTime -> RealTime
warp (WarpFunction f) t = _warp f t
warp (WarpLinear w) t = toReal t * _stretch w + _shift w

-- | The inverse of 'warp'.  I originally would fail when the RealTime
-- doesn't occur in the Warp, but now I extend it in the same way as
-- 'warp'.  Failing caused awkwardness with events at the end of the score.
unwarp :: Warp -> RealTime -> ScoreTime
unwarp (WarpFunction f) = _unwarp f
unwarp (WarpLinear w) = toScore . (/ _stretch w) . subtract (_shift w)

-- | 1:1 identity warp.  Previously I could detect this to optimize it away,
-- but since 'compose' is cheap now, I might not need that anymore.
identity :: Warp
identity = WarpLinear (Linear 0 1)

signalIdentity :: Warp
signalIdentity = fromSignal $ Signal.fromPairs
    [(0, 0), (RealTime.large, RealTime.toSeconds RealTime.large)]

-- | Create a Warp from a signal and its inverse.  This assumes the signal
-- is monotonically increasing.
--
-- Times <0 always pass through unchanged.  This is because warps start at 0,
-- since tracks start at 0, but events may be moved before it.  Since there's
-- no tempo data there, I need to make something up, and I might as well make
-- up id.
-- TODO error on empty signal? or id?
fromSignal :: Signal.Warp -> Warp
fromSignal signal = WarpFunction $ Function
    { _warp = forward
    , _unwarp = backward
    }
    where
    forward t
        | t < 0 = toReal t
        | otherwise = RealTime.seconds $ Signal.at signal (toReal t)
    backward t
        | t < 0 = toScore t
        | otherwise = ScoreTime.fromDouble $ Signal.at inverted t
        where inverted = Signal.invert signal

compose :: Warp -> Warp -> Warp
compose (WarpLinear (Linear shift1 stretch1))
        (WarpLinear (Linear shift2 stretch2)) =
    WarpLinear $ Linear (shift1 + shift2 * stretch1) (stretch1 * stretch2)
compose (WarpFunction (Function warp1 unwarp1))
        (WarpFunction (Function warp2 unwarp2)) =
    WarpFunction $ Function
        { _warp = warp1 . toScore . warp2
        , _unwarp = unwarp2 . toReal . unwarp1
        }
compose (WarpLinear linear) (WarpFunction f) =
    compose (toFunction linear) (WarpFunction f)
compose (WarpFunction f) (WarpLinear linear) =
    compose (WarpFunction f) (toFunction linear)

toFunction :: Linear -> Warp
toFunction w = stretch (toScore (_stretch w)) $
    shift (toScore (_shift w)) signalIdentity

-- | "See 'Warp'.
shift :: ScoreTime -> Warp -> Warp
shift 0 w = w
shift x (WarpFunction (Function warp unwarp)) = WarpFunction $ Function
    { _warp = warp . (+x)
    , _unwarp = subtract x . unwarp
    }
shift x (WarpLinear linear) = WarpLinear $ Linear
    { _shift = _shift linear + _stretch linear * toReal x
    , _stretch = _stretch linear
    }

-- | See 'Warp'.
--
-- Previously, this would disallow <=0 stretch, but it turns out to be useful
-- to stretch events to 0, and to negative durations.
stretch :: ScoreTime -> Warp -> Warp
stretch 1 w = w
stretch factor (WarpFunction (Function warp unwarp)) = WarpFunction $ Function
    { _warp = warp . (*factor)
    , _unwarp = (/factor) . unwarp
    }
stretch factor (WarpLinear linear) = WarpLinear $ Linear
    { _shift = _shift linear
    , _stretch = toReal factor * _stretch linear
    }

-- | Tempo is the reciprocal of the derivative of the warp.
tempoAt :: Warp -> ScoreTime -> Double
tempoAt w t = case isLinear w of
    Just (Linear { _stretch }) -> 1 / RealTime.toSeconds _stretch
    Nothing -> 1 / ((r1 - r0) / (t1 - t0))
        where
        r0 = RealTime.toSeconds $ warp w t
        r1 = RealTime.toSeconds $ warp w (t + ScoreTime.fromDouble eta)
        t0 = ScoreTime.toDouble t
        t1 = t0 + eta
        -- This is arbitrary, but affects the minimum resolution of tempo
        -- changes it will notice.
        eta = 0.0125

-- * utils

unwarpSignal :: Warp -> Signal.Control -> Signal.Display
unwarpSignal w = Signal.coerce . Signal.mapX (toReal . unwarp w)

toReal :: ScoreTime -> RealTime
toReal = RealTime.fromScore
