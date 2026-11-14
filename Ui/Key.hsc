-- Copyright 2013 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

module Ui.Key (
    Key(..), Modifier(..)
    , toMouse
    , toLabel, showModifier
    , decodeKey, decodeModifiers
) where
import Prelude hiding (Char, Left, Right)
import           Data.Bits ((.&.))
import qualified Data.Char as Char
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified System.Info

import           Foreign.C
import           Global

-- Actually I just need FL/Fl_Enumerations.H
#include "Ui/c_interface.h"


-- | A keystroke.  For 'Char', this is always the unshifted version.  So
-- assuming that , and < live on the same keycap, you will will see
-- Shift + Char \',\', not Char \'<\'.
data Key = Char Char.Char
    | Escape | Backspace | Tab | Enter | Print | KScrollLock
    | Pause | Insert | Home | PageUp | Delete | End | PageDown
    | Left | Up | Right | Down
    | ShiftL | ShiftR | ControlL | ControlR | KCapsLock | AltL | AltR
    | MetaL | MetaR | Menu | KNumLock | KPEnter
    | Keypad Char.Char
    | Function -- fn key on macbook
    | Unknown Int
    deriving (Eq, Ord, Show)

data Modifier
    = Shift | CapsLock | Control | Alt | NumLock | Meta | ScrollLock
    | Mouse Int
    deriving (Eq, Ord, Show)

instance Pretty Key where
    pretty (Char ' ') = "␣" -- unicode space symbol
    pretty (Char c) = Text.singleton c
    pretty key = Text.toLower $ showt key

instance Pretty Modifier where pretty = showt

toMouse :: Modifier -> Maybe Int
toMouse = \case
    Mouse n -> Just n
    _ -> Nothing

isDarwin :: Bool
isDarwin = System.Info.os == "darwin"

toLabel :: Key -> Text
toLabel = if isDarwin then toLabelMac else toLabelNormal

toLabelNormal :: Key -> Text
toLabelNormal = \case
    Char ' ' -> "space"
    Char char -> Text.singleton char
    ControlL -> "ctl"
    ControlR -> "ctlr"
    Keypad char -> "kp-" <> Text.singleton char
    Unknown n -> "?" <> showt n
    Escape -> "esc"
    Delete -> "del"
    Function -> "fn"
    KCapsLock -> "caps"
    Left -> "←"
    Up -> "↑"
    Down -> "↓"
    Right -> "→"
    key -> Text.toLower (showt key)

toLabelMac :: Key -> Text
toLabelMac = \case
    AltL -> "optl"
    AltR -> "optr"
    MetaL -> "cmdl"
    MetaR -> "cmdr"
    Backspace -> "del"
    key -> toLabelNormal key

showModifier :: Modifier -> Text
showModifier =
    if isDarwin then showModifierMac else txt . map Char.toLower . show

showModifierMac :: Modifier -> Text
showModifierMac = \case
    Alt -> "opt"
    Meta -> "cmd"
    mod -> txt $ map Char.toLower $ show mod

decodeKey :: CInt -> Key
decodeKey code
    | code /= (#const FL_KP_Enter)
        && (#const FL_KP) < code && code <= (#const FL_KP_Last)
            = Keypad (toEnum (fromIntegral (code - (#const FL_KP))))
    | code <= 127 = Char (unshift (toEnum (fromIntegral code)))
    | otherwise = case code of
        (#const FL_Escape) -> Escape
        (#const FL_BackSpace) -> Backspace
        (#const FL_Tab) -> Tab
        (#const FL_Enter) -> Enter
        (#const FL_Print) -> Print
        (#const FL_Scroll_Lock) -> KScrollLock
        (#const FL_Pause) -> Pause
        (#const FL_Insert) -> Insert
        (#const FL_Home) -> Home
        (#const FL_Page_Up) -> PageUp
        (#const FL_Delete) -> Delete
        (#const FL_End) -> End
        (#const FL_Page_Down) -> PageDown
        (#const FL_Left) -> Left
        (#const FL_Up) -> Up
        (#const FL_Right) -> Right
        (#const FL_Down) -> Down
        (#const FL_Shift_L) -> ShiftL
        (#const FL_Shift_R) -> ShiftR
        (#const FL_Control_L) -> ControlL
        (#const FL_Control_R) -> ControlR
        (#const FL_Caps_Lock) -> KCapsLock
        (#const FL_Alt_L) -> AltL
        (#const FL_Alt_R) -> AltR
        (#const FL_Meta_L) -> MetaL
        (#const FL_Meta_R) -> MetaR
        (#const FL_Menu) -> Menu
        (#const FL_Num_Lock) -> KNumLock
        (#const FL_KP_Enter) -> KPEnter
        _ -> Unknown (fromIntegral code)

decodeModifiers :: CInt -> Set Modifier
decodeModifiers code = foldr add Set.empty pairs
    where
    add (bit, mod) mods
        | bit .&. code /= 0 = Set.insert mod mods
        | otherwise = mods
    pairs =
        [ ((#const FL_SHIFT), Shift)
        , ((#const FL_CAPS_LOCK), CapsLock)
        , ((#const FL_CTRL), Control)
        , ((#const FL_ALT), Alt)
        , ((#const FL_NUM_LOCK), NumLock)
        , ((#const FL_META), Meta)
        , ((#const FL_SCROLL_LOCK), ScrollLock)
        , ((#const FL_BUTTON1), Mouse 1)
        , ((#const FL_BUTTON2), Mouse 2)
        , ((#const FL_BUTTON3), Mouse 3)
        , ((#const FL_BUTTON4), Mouse 4)
        , ((#const FL_BUTTON5), Mouse 5)
        ]

unshift :: Char.Char -> Char.Char
unshift
    | isDarwin = \c -> Map.findWithDefault c c unshiftedOsxUsa
    | otherwise = id

-- | Map a shifted symbol back to its unshifted variant for a US key layout.
-- This is because fltk has a bug on OS X that makes shifted symbols emit the
-- key text, rather than the keycap.
unshiftedOsxUsa :: Map.Map Char.Char Char.Char
unshiftedOsxUsa = Map.fromList
    [ ('~', '`'), ('_', '-'), ('+', '=')
    , ('{', '['), ('}', ']'), ('|', '\\')
    , (':', ';'), ('"', '\'')
    , ('<', ','), ('>', '.'), ('?', '/')
    ]
