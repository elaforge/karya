-- Copyright 2014 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

module Derive.Scale.Legong_test where
import qualified Data.Map as Map
import qualified Data.Vector as Vector

import qualified Derive.Derive as Derive
import qualified Derive.Scale as Scale
import qualified Derive.Scale.BaliScales as BaliScales
import qualified Derive.Scale.Legong as Legong
import qualified Derive.Scale.McPhee as McPhee
import qualified Derive.Scale.ScaleTest as ScaleTest

import qualified Perform.Pitch as Pitch

import           Util.Test


test_note_to_call :: Test
test_note_to_call = do
    let run scale title = ScaleTest.noteToCall scale title
        ding = from4i True Legong.larasRambat

    -- 4i is close to middle C (60nn).
    equal (run "legong" "" ["4i"]) ([Just (head ding)], [])
    equal (run "legong" "" ["5i"]) ([Just (ding !! 7)], [])
    -- *legong-c is centered around pemade middle ding
    let i5 = drop 7 ding
    equal (run "legong-c" "" ["1"]) ([Just (head i5)], [])
    equal (run "legong-pemade" "" ["i-"]) ([Just (head i5)], [])
    equal (run "legong-pemade" "" ["i-", "o-", "e-"]) (map Just (take 3 i5), [])

    equal (run "legong" "" ["tuning=isep | -- 4i"])
        ([Just (head (from4i False Legong.larasRambat))], [])
    equal (run "legong" "" ["4i", "4o", "4e", "4e#"])
        (map Just (take 4 ding), [])

    equal (run "legong | key=baro" ""
            ["4i", "4o", "4e", "4e#", "4u", "4a", "4a#", "5i"])
        (map Just (take 8 (drop 2 ding)), [])

    -- Baro ding == selisir's deng.
    equal (run "legong | key=baro" "" ["4i"])
        (run "legong | key=selisir" "" ["4e"])

test_cipher :: Test
test_cipher = do
    let run = ScaleTest.noteToCall "legong-c" ""
        i5 = drop 7 (from4i True Legong.larasRambat)
    -- Out-of-key notes get their own digits.
    equal (run ["1", "2", "3", "4", "5", "6", "7", "`1^`"])
        (map Just (take 8 i5), [])
    let legongC = ScaleTest.getScale Legong.scales "legong-c"
        transpose t steps note =
            Scale.scaleShow legongC mempty
            =<< Scale.scaleTranspose legongC t mempty steps
            =<< Scale.scaleRead legongC mempty note
    -- Diatonic transposition in the default key skips 4 and 7.
    equal (map (transpose Derive.Diatonic 1) ["1", "2", "3", "5", "6"])
        (map Right ["2", "3", "5", "6", "`1^`"])
    equal (map (transpose Derive.Diatonic (-1)) ["1", "2", "3", "5", "6"])
        (map Right ["`6.`", "1", "2", "3", "5"])
    equal (map (transpose Derive.Chromatic 1) ["3", "4", "6", "7"])
        (map Right ["4", "5", "7", "`1^`"])

test_note_to_call_mcphee :: Test
test_note_to_call_mcphee = do
    let run laras key = ScaleTest.noteToCall "legong"
            ("laras=" <> laras <> " | " <> "key=" <> key)
    -- Ensure that when I convert tembung to selisir, I get ding in
    -- the correct place according to McPhee.
    equal (run "gambuh-tabanan" "selisir" ["4i", "4o", "4e"])
        (map (Just . Pitch.hzToNn) [280, 303, 325], [])

Just laras = Map.lookup "gambuh-tabanan" Legong.laras
larasNns = map Pitch.hzToNn $ McPhee.hz $ McPhee.saihPitu !! 4

selisirNns = Vector.toList $ BaliScales.larasUmbang laras
selisirHz = map Pitch.nnToHz selisirNns

test_input_to_note :: Test
test_input_to_note = do
    let f scale key = ScaleTest.inputToNote scale
            (maybe mempty ScaleTest.keyEnviron key)
        invalid = "invalid input"

    -- Ding is relative, so the input pattern is always the same.
    let pattern =
            [ "4i", invalid, "4o", invalid, "4e", "4e#", "4u", invalid
            , "4a", "4a#", "5i", invalid
            ]
        keys = [(4, pc, acc) | pc <- [0..5], acc <- [0, 1]]
    equal (map (f legong (Just "selisir")) keys) pattern
    equal (map (f legong (Just "baro")) keys) pattern
    equal (map (f legong (Just "tembung")) keys) pattern

    let legongPemade = ScaleTest.getScale Legong.scales "legong-pemade"
    equal (map (f legongPemade Nothing) $
            take 12 [(oct, pc, 0) | oct <- [4..6], pc <- [0..4]])
        [ invalid, "o_", "e_", "u_", "a_", "i-", "o-", "e-", "u-", "a-"
        , "i^", invalid
        ]

legong :: Scale.Scale
legong = ScaleTest.getScale Legong.scales "legong"

from4i :: Bool -> BaliScales.Laras -> [Pitch.NoteNumber]
from4i umbang laras = drop (2 + 5) $ Vector.toList (nns laras)
    where
    nns = if umbang then BaliScales.larasUmbang else BaliScales.larasIsep
    -- 2 to undo 'Legong.extend', 5 to get to ding
