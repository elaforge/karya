-- Copyright 2013 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

{- | The main attributes of an event are its duration and text.  The starting
    time is actually in the Track.

    Events can display a signal, which will be rendered in the background in
    one of a few ways: a color, or a graph.

    The text in events never changes size, even when you zoom in or out.  If
    an Event gets too small for its text, it collapses into a blue chunk,
    which is the standard color for some data that didn't fit.

    The beginning of the Event is marked with a red line.  The text will begin
    slightly below the line, but still try to fit within the event.  If the
    Event end doesn't give room for the text, the text will overlap the line
    so that its bottom touches the bottom of the Event.  If there is no room
    for the text at all, because of other text or the top of the Event, the
    text will disappear and the line will be blue, to mark hidden text.

    No Event may overlap another Event on the same Track.
-}
module Ui.Event (
    -- * types
    Event
    , Stack(..), IndexKey, event
    , clearIntegration
    -- * access
    , start, duration, text, style, stack
    , start_, duration_, text_, style_, stack_, end_
    , setTextRaw
    , end, range, overlaps, min, max
    -- ** Orientation
    , orientation, orientationOf
    , isNegative, isPositive
    -- * modify
    , unmodified
    , setStart, setEnd
    , place, round
    -- * misc
    , internEvent
    -- * style
    , EventStyle
) where
import           Prelude hiding (round, min, max)
import qualified Prelude
import qualified Control.DeepSeq as DeepSeq
import qualified Data.Map as Map
import qualified Data.Text as Text

import qualified Util.FFI as FFI
import qualified Util.Lens as Lens
import qualified Util.Pretty as Pretty
import qualified Util.Serialize as Serialize
import           Util.Serialize (get, put)
import qualified Ui.ScoreTime as ScoreTime
import qualified Ui.Style as Style
import qualified Ui.Types as Types

import qualified Derive.Stack as Stack
import qualified App.Config as Config

import           ForeignC
import           Global
import           Types


-- * types

data Event = Event
    { _start :: TrackTime
    , _duration :: TrackTime
    , _text :: Text
    -- | Each event can have its own style.  However, in practice, because I
    -- want events to use styles consistently I set them automatically via
    -- 'EventStyle'.  This way is less flexible, but it's one less bit of state
    -- to get out of sync.
    --
    -- TODO the only actual information in here is 'unmodified', which is set
    -- by integration.  It would be nicer to remove this entirely, or at least
    -- replace with an unmodified flag, but it would then be a bit annoying
    -- because then I couldn't use Storable Event, due to the extra StyleId
    -- argument.  That and Serialize becomes incompatible.
    , _style :: Style.StyleId
    -- | Set if this event was integrated from another event or separate
    -- score language.  If it's not set, it's considered a manual addition
    -- and will be merged rather than changed when the source changes.
    -- eventStyle will set '_style' by this to visually differentiate.
    , _stack :: Maybe Stack
    } deriving (Eq, Ord, Show)

data Stack = Stack
    -- | If this integrated event came from derive output, it's the stack of
    -- the event that generated it.  If it's from a separate score language,
    -- the convention is to have a dummy Stack.Call with the 'Block.SourceKey'
    -- to identify the source.  It's not used for integrate merge like
    -- 'stackKey', it's just documentation.
    { stackStack :: Stack.Stack
    , stackKey :: IndexKey
    } deriving (Eq, Ord, Show)

instance DeepSeq.NFData Stack where
    rnf = DeepSeq.rnf . stackStack

{- | This is the original position of the event on the destination track as
    last integrated, before manual edits.  I can use this to find the
    (hopefully) equivalent event from the next integration to apply it even if
    the event has been moved or altered.

    Keying on just the position has the effect that moving an event means to
    move any event that is generated at that position.  This might be perfectly
    reasonable or even desirable since it's easier to understand.  I'll have to
    see what kinds of edits and what kinds of reintegrations are likely in
    practice.
-}
type IndexKey = TrackTime

instance DeepSeq.NFData Event where
    rnf = DeepSeq.rnf . stack

instance Pretty Event where
    format (Event start dur bs _style stack) =
        "Event" <> Pretty.format (start, dur, bs, stack)

instance Pretty Stack where
    format (Stack stack key) =
        Pretty.format (Pretty.format stack, Pretty.format key)

-- | Event constructor.
event :: ScoreTime -> ScoreTime -> Text -> Event
event start dur text = Event
    { _start = start
    , _duration = dur
    , _text = text
    , _style = Config.defaultStyle
    , _stack = Nothing
    }

-- | Recreate the event without the integrated-from metadata.
clearIntegration :: Event -> Event
clearIntegration e = event (start e) (duration e) (text e)

-- * access

-- Don't allow direct modification.

start :: Event -> TrackTime
start = _start

duration :: Event -> TrackTime
duration = _duration

text :: Event -> Text
text = _text

style :: Event -> Style.StyleId
style = _style

stack :: Event -> Maybe Stack
stack = _stack

start_ :: Lens Event TrackTime
start_ = eventLens True _start (\val event -> event { _start = val })

duration_ :: Lens Event TrackTime
duration_ =
    eventLensEq eq True _duration (\val event -> event { _duration = val })
    where eq a b = a == b && ScoreTime.isNegative a == ScoreTime.isNegative b

text_ :: Lens Event Text
text_ = eventLens True _text (\val event -> event { _text = val })

setTextRaw :: Text -> Event -> Event
setTextRaw t event = event { _text = t }

style_ :: Lens Event Style.StyleId
style_ = eventLens False _style (\val event -> event { _style = val })
    -- It was counterproductive when setting the style would also cause
    -- 'modified' to set the style to something else!

stack_ :: Lens Event (Maybe Stack)
stack_ = eventLens False _stack (\val event -> event { _stack = val })
    -- Stack sets the event as integrated, which is only done by integration,
    -- and hence not considered 'modified'.

-- | Return the position at the end of the event.  If it has a negative
-- duration, this will be before the 'start'.
end :: Event -> ScoreTime
end e = start e + duration e

end_ :: Lens Event TrackTime
end_ = Lens.lens end (\event t -> duration_ #= t - start event $ event)

range :: Event -> (ScoreTime, ScoreTime)
range e = (min e, max e)

overlaps :: ScoreTime -> Event -> Bool
overlaps p event
    | start event == p = True
    | isPositive event = start event <= p && p < end event
    | otherwise = end event < p && p <= start event

min, max :: Event -> ScoreTime
min e = Prelude.min (start e) (end e)
max e = Prelude.max (start e) (end e)

-- ** lens

eventLens :: Eq a => Bool -> (Event -> a) -> (a -> Event -> Event)
    -> Lens.Lens Event a
eventLens = eventLensEq (==)

eventLensEq :: (a -> a -> Bool) -> Bool -> (Event -> a)
    -> (a -> Event -> Event) -> Lens.Lens Event a
eventLensEq eq setModified field set = Lens.lens field update
    where
    update event val
        | field event `eq` val = event
        | setModified = modified (set val event)
        | otherwise = set val event

-- ** Orientation

orientation :: Event -> Types.Orientation
orientation = orientationOf . duration

orientationOf :: TrackTime -> Types.Orientation
orientationOf t
    | ScoreTime.isNegative t = Types.Negative
    | otherwise = Types.Positive

isNegative :: Event -> Bool
isNegative = ScoreTime.isNegative . duration

isPositive :: Event -> Bool
isPositive = not . isNegative

-- * modify

-- | If this was an integrated event, it might have the unmodified style.
-- Set it to modified now so I don't have to wait for the next integration.
modified :: Event -> Event
modified = style_ %= Config.modifiedStyle

-- | Mark this is a generated event, which has not yet been modified.
unmodified :: Event -> Event
unmodified = style_ %= Config.unmodifiedStyle

-- | Move the start only.  This could invert the duration if the start moves
-- past the end.
setStart :: ScoreTime -> Event -> Event
setStart p event = place p (end event - p) event

-- | Redundant with the 'end_' lens, but here for symmetry with 'set_start'.
setEnd :: ScoreTime -> Event -> Event
setEnd = (end_ #=)

place :: ScoreTime -> ScoreTime -> Event -> Event
place start dur event = modified $ event { _start = start, _duration = dur }

-- | Round event times as described in 'ScoreTime.round'.
--
-- TODO used by Events, do I really need this?
round :: Event -> Event
round event = event
    { _start = ScoreTime.round (start event)
    , _duration = ScoreTime.round (duration event)
    }
    -- This directly modifies the Event to avoid 'modified', since this is
    -- logically not a modification, just a tweak to (try to) avoid floating
    -- point problems.

-- * misc

internEvent :: Map.Map Text (Text, Int) -> Event
    -> (Map.Map Text (Text, Int), Event)
internEvent table event = case Map.lookup (text event) table of
    Nothing -> (Map.insert (text event) (text event, 1) table, event)
    Just (interned, count) ->
        ( Map.insert interned (interned, count+1) table
        , event { _text = interned }
        )

-- * style

-- | This is called on events before they go to the UI, to be used for "syntax
-- highlighting", i.e. it can set the style depending on the event, but the
-- change in style won't be saved in the event itself.
type EventStyle = Text -- ^ track title
    -> Event -> Style.StyleId

-- * serialize

instance Serialize.Serialize Event where
    put (Event start dur text style stack) =
        put start >> put dur >> put text >> put style >> put stack
    get = do
        start :: ScoreTime <- get
        dur :: ScoreTime <- get
        text :: Text <- get
        style :: Style.StyleId <- get
        stack :: Maybe Stack <- get
        return $ Event start dur text style stack

instance Serialize.Serialize Stack where
    put (Stack a b) = put a >> put b
    get = do
        stack :: Stack.Stack <- get
        key :: IndexKey <- get
        return $ Stack stack key

-- * storable

#include "Ui/c_interface.h"

instance CStorable Event where
    sizeOf _ = #size Event
    alignment _ = alignment (0 :: CDouble)
    poke = pokeEvent
    peek = error "Event peek unimplemented"

pokeEvent :: Ptr Event -> Event -> IO ()
pokeEvent eventp (Event start dur text (Style.StyleId styleId) _) = do
    -- Must be freed by the caller, EventTrack::draw_area.
    textp <- if Text.null text
        then return nullPtr else FFI.newCString0 text
    (#poke Event, start) eventp start
    (#poke Event, duration) eventp dur
    (#poke Event, text) eventp textp
    (#poke Event, style_id) eventp styleId
