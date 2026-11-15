-- Copyright 2013 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

{- | Receive events from the C++ UI layer, package them up nicely, and forward
    them on to the event handling mechanism (the responder).
-}
module Ui.UiMsg (
    UiMsg(..)
    , Context(..)
    , FloatingInput(..)
    , Track(..)
    , Msg(..)
    , UiUpdate(..)
    , MsgEvent(..)
    , MouseEvent(..)
    , AuxMsg(..)
    , MouseState(..)
    , KbdState(..)
    , showShort
    , showModifiers
) where
import qualified Data.Set as Set
import qualified Data.Text as Text

import qualified Util.Lists as Lists
import qualified Util.Rect as Rect
import qualified Ui.Block as Block
import qualified Ui.Id as Id
import qualified Ui.Key as Key
import qualified Ui.Types as Types

import           Global
import           Types


-- | Technically not all UiMsgs have a Context, but it's easier to give
-- everyone a Context since it can be all Nothing anyway.
data UiMsg = UiMsg Context Msg
    deriving (Show)

data Context = Context
    { ctxFocus :: Maybe ViewId
    -- | Index into block tracks.  The TrackNum will be one greater than the
    -- last track if the cursor has moved beyond it.
    , ctxTrack :: Maybe (TrackNum, Track)
    -- | Indicates that the msg originated from the floating input.
    -- It should be an 'UpdateInput'.
    , ctxFloatingInput :: FloatingInput
    } deriving (Show)

data FloatingInput = NoFloating | FloatingTrack | FloatingSkeleton
    deriving (Show, Eq)

-- | Whether the context is on the track itself or the skeleton display above
-- the track.
--
-- There are a few cases where there is a track but no position and it
-- *doesn't* mean SkeletonDisplay, namely UpdateTrackWidth and UpdateInput.
-- However, those cases are handled in a specific place while Track goes on
-- to become a mouse Modifier, so I don't mind if the former is a little
-- awkward for the benefit of the latter.
data Track = Track TrackTime | SkeletonDisplay | Divider
    deriving (Eq, Ord, Show)

-- | Corresponds to UiMsg::MsgType enum.
--
-- Each UiUpdate has a ViewId which is separate from the focus.  This is
-- because they can happen to an unfocused view, e.g. on OS X UpdateViewResize
-- and UpdateClose.
--
-- TODO move modifiers up to Context?
-- Otherwise when I lose a key up or mouse up, it will take until the
-- next MsgEvent to fix it.
data Msg
    = MsgEvent (Set Key.Modifier) MsgEvent
    | UiUpdate ViewId UiUpdate
    -- | Give screen dimensions: screen number, total screens, rect.  This
    -- is a UiUpdate but it doesn't have a ViewId.
    | UpdateScreenSize Int Int Rect.Rect
    deriving (Eq, Ord, Show)

-- | These are generated when the UI is manipulated directly and makes changes
-- to its own state.  They are like Ui.Update except in the opposide
-- direction: fltk telling haskell what changes occurred.
data UiUpdate
    -- | Nothing means the text didn't change, but a msg is being sent anyway
    -- since that's the only way I know the floating edit input has closed.
    = UpdateInput (Maybe Text)
    | UpdateTrackScroll Types.Width
    | UpdateTimeScroll ScoreTime
    -- | Size of entire block window, and padding.
    | UpdateViewResize Rect.Rect Block.Padding
    -- | TrackWidth.width, TrackWidth.suggestedWidth
    | UpdateTrackWidth Types.Width Types.Width
    -- | The given view was closed.
    | UpdateClose
    deriving (Eq, Ord, Show)

-- | MsgType.msgEvent, which is a fltk event.
data MsgEvent
    = Mouse MouseEvent
    -- | The Char is the text that this key wants to enter, if any.  The Key is
    -- just the keycap, without taking shift or other modifiers into account.
    | Kbd KbdState Key.Key (Maybe Char)
    | AuxMsg AuxMsg
    | Unhandled Int
    deriving (Eq, Ord, Show)

data MouseEvent = MouseEvent
    { mouseState :: MouseState
    , mouseCoords :: (Int, Int)
    -- | As per fltk, 0 is the first click, 1 is a double click, etc.
    , mouseClicks :: Int
    , mouseIsClick :: Bool
    } deriving (Eq, Ord, Show)

-- | Most of these are unused, but are included here for completeness.
data AuxMsg = Enter | Leave | Focus | Unfocus | Shortcut | Deactivate
    | Activate | Hide | Show
    deriving (Eq, Ord, Show)

data MouseState
    = MouseMove
    | MouseDrag Types.MouseButton
    | MouseDown Types.MouseButton
    | MouseUp Types.MouseButton
    deriving (Eq, Ord, Show)
data KbdState = KeyDown | KeyRepeat | KeyUp deriving (Eq, Ord, Show)

instance Pretty MouseState where pretty = showt
instance Pretty KbdState where pretty = showt

-- | Like 'pretty', but more compact.  Only show the most important bits.
showShort :: UiMsg -> Text
showShort = \case
    UiMsg _ctx (MsgEvent mods evt) -> showModifiers mods <> " " <> case evt of
        Mouse (MouseEvent { mouseState }) -> showt mouseState
        Kbd kstate key _maybeChar -> mconcat $ concat
            [ [pretty key]
            , case kstate of
                KeyDown -> []
                KeyUp -> ["(u)"]
                KeyRepeat -> ["(r)"]
            ]
        AuxMsg msg -> showt msg
        Unhandled x -> "Unhandled: " <> showt x
    UiMsg _ctx (UiUpdate vid update) -> Id.identText vid <> ":" <> word update
    UiMsg _ctx (UpdateScreenSize {}) -> "UpdateScreenSize"
    where
    word :: Show a => a -> Text
    word = fromMaybe "" . Lists.head . Text.words . showt

instance Pretty UiMsg where
    pretty = Text.unwords . \case
        UiMsg ctx (MsgEvent mods evt) -> (showModifiers mods :) $ case evt of
            Mouse mouse -> [pretty mouse, pretty ctx]
            Kbd kstate key maybeChar ->
                [ "Kbd:", showt kstate, showt key
                , maybe "" (\c -> "(" <> Text.singleton c <> ") ") maybeChar
                    <> pretty ctx
                ]
            AuxMsg msg -> ["Aux:", showt msg, pretty ctx]
            Unhandled x -> ["Unhandled:", showt x]
        UiMsg ctx msg -> [showt msg, pretty ctx]

showModifiers :: Set Key.Modifier -> Text
showModifiers = mconcat . map ((<>"+") . showt) . Set.toList

instance Pretty MouseEvent where
    pretty (MouseEvent mstate coords clicks isClick) = Text.unwords
        [ "Mouse:", showt mstate, showt coords
        , "click:", showt isClick, showt clicks
        ]

instance Pretty Context where
    pretty (Context focus track floatingInput) = "{" <> contents <> "}"
        where
        contents = Text.unwords $ filter (not . Text.null)
            [ showMaybe "focus" focus
            , maybe "" showTrack track
            , showt floatingInput
            ]
        showTrack (tnum, track) =
            "track=" <> showt tnum <> ":" <> pretty track
        showMaybe desc = maybe "" (\v -> desc <> "=" <> showt v)

instance Pretty Track where
    pretty (Track pos) = "track:" <> pretty pos
    pretty Divider = "div"
    pretty SkeletonDisplay = "skel"
