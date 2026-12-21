-- Copyright 2013 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

-- | Echo and delay oriented calls.
--
-- TODO event delay
module Derive.C.Prelude.Delay (library) where
import qualified Util.Control as Control
import qualified Derive.Args as Args
import qualified Derive.Call as Call
import qualified Derive.Call.Ly as Ly
import qualified Derive.Call.Module as Module
import qualified Derive.Call.Post as Post
import qualified Derive.Call.Tags as Tags
import qualified Derive.Derive as Derive
import qualified Derive.Library as Library
import qualified Derive.Score as Score
import qualified Derive.Sig as Sig
import qualified Derive.Stream as Stream
import qualified Derive.Typecheck as Typecheck

import qualified Perform.RealTime as RealTime

import           Types


library :: Library.Library
library = Library.transformers
    [ ("d", cDelay)
    , ("e-delay", cEventDelay)
    , ("echo", cEcho)
    , ("e-echo", cEventEcho)
    ]
    <> Library.transformers
    [ ("d", cDelayC :: Derive.Transformer Derive.Control)
    ]
    <> Library.transformers
    [ ("d", cDelayC :: Derive.Transformer Derive.Pitch)
    ]

-- * note calls

cDelay :: Derive.Transformer Derive.Note
cDelay = Derive.transformer Module.prelude "delay" Tags.ly
    ("Simple abstract delay. As with `echo`, abstract means it happens in the\
    \ score, so events may not be delayed evenly if the tempo is changing."
    ) $ Sig.callt
    ( Sig.defaulted "time" (0.1 :: RealTime) "Delay time."
    ) $ \(Typecheck.RealTimeFunction time) args deriver ->
    Ly.whenLilypond deriver $ do
        start <- Args.realStart args
        delay <- Call.scoreDuration start (time start)
        Derive.at delay deriver

cEventDelay :: Derive.Transformer Derive.Note
cEventDelay = Derive.transformer Module.prelude "delay" Tags.ly
    ("Concrete delay.  Directly move events.  Rather than delaying the whole\
    \ block or track once, this individually delays each event."
    ) $ Sig.callt
    ( Sig.defaulted "time" (0.1 :: RealTime) "Delay time."
    ) $ \time _args deriver ->
    Ly.whenLilypond deriver $ Post.emap1_ (delayEvent time) <$> deriver
    where
    delayEvent time event = Score.move (+ time (Score.eventStart event)) event

cDelayC :: Derive.Taggable a => Derive.Transformer a
cDelayC = Derive.transformer Module.prelude "delay" mempty
    "Simple delay for control and pitch tracks."
    $ Sig.callt
    ( Sig.defaulted "time" (Typecheck.real 0.1) "Delay time."
    ) $ \(Typecheck.DefaultReal time) args deriver -> do
        start <- Args.realStart args
        delay <- Call.scoreDuration start time
        Derive.at delay deriver

-- TODO typed delay time
cEcho :: Derive.Transformer Derive.Note
cEcho = Derive.transformer Module.prelude "echo" mempty
    ("Abstract echo. This means the echoes happen in score time, so they will\
    \ change tempo with the rest of the score, and their derivation may\
    \ change due to different dynamics.\
    \\nThe controls are only sampled at the beginning of the echo,\
    \ so you can't vary them over the scope of the echo like you can\
    \ with `e-echo`."
    ) $ Sig.callt ((,,)
    <$> Sig.defaulted "delay" (1 :: ScoreTime) "Delay time."
    <*> Sig.defaulted "feedback" (0.4 :: Double)
        "The dyn of each echo is multiplied by this amount."
    <*> Sig.defaulted "times" (1 :: Int)
        "Number of echoes, not counting the original."
    ) $ \(delay, feedback, times) _args -> echo delay feedback times

echo :: ScoreTime -> Double -> Int -> Derive.NoteDeriver -> Derive.NoteDeriver
echo delay feedback times deriver
    | times <= 0 = deriver
    | otherwise = deriver <> Derive.shiftControls delay (Derive.at delay
        (Call.multiplyDynamic feedback $ echo delay feedback (times - 1)
            deriver))

-- | This echo works directly on Events.
--
-- Args are the same as 'cEcho', except that their signals are sampled at
-- every event, so parameters can vary over the course of the effect.
cEventEcho :: Derive.Transformer Derive.Note
cEventEcho = Derive.transformer Module.prelude "e-echo" Tags.postproc
    ("Concrete echo.  All events are delayed by the same amount.  Also, the\
    \ parameter signals are sampled at every event, so they can vary\
    \ over the course of the echo."
    ) $ Sig.callt ((,,)
    <$> Sig.defaulted "delay" (1 :: RealTime) "Delay time."
    <*> Sig.defaulted "feedback" (0.4 :: Double)
        "The dyn of each echo is multiplied by this amount."
    <*> Sig.defaulted "times" (1 :: Int)
        "Number of echoes, not counting the original."
    ) $ \(delay, feedback, times) _args deriver -> do
        events <- deriver
        delay <- pure $ Post.realTimeControl delay events
        feedback <- pure $ Post.control feedback events
        times <- pure $ map floor $ Post.control times events
        pure $ Post.emapAsc_ (Control.uncurry4 echoEvent)
            (Stream.zip4 delay feedback times events)

-- TODO this modifies the signals to shift by the given amount of time, which
-- is inefficient if there is a lot of signal data.  I could store a shift
-- with the event or the signals, but I'm not sure that would actually be
-- more efficient unless the signals are shifted more than once.
echoEvent :: RealTime -> Double -> Int -> Score.Event -> [Score.Event]
echoEvent delay feedback times event = event : map (echo event) [1..times]
    where
    echo event n = Score.modifyDynamic (*feedback^n) $ Score.move (+d) event
        where d = delay * RealTime.seconds (fromIntegral n)
