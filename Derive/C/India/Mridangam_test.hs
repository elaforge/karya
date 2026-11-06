-- Copyright 2015 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

module Derive.C.India.Mridangam_test where
import qualified Util.Lists as Lists
import qualified Derive.C.India.Mridangam as Mridangam
import qualified Derive.Derive as Derive
import qualified Derive.DeriveTest as DeriveTest
import qualified Derive.Score as Score

import qualified Ui.UiTest as UiTest
import qualified User.Elaforge.Instrument.Kontakt as Kontakt

import           Global
import           Util.Test


test_sequence :: Test
test_sequence = do
    let run = DeriveTest.extract extract . deriveTracks ""
        extract e = (Score.eventStart e, DeriveTest.eAttributes e)
    equal (run [(2, 5, "seq ktkno")])
        (zip (Lists.range_ 2 1) ktkno, [])
    -- D is two strokes together, and _ or space are rest.
    equal (run [(2, 5, "seq 'k_D t'")])
        ([(2, "+ki"), (4, "+thom"), (4, "+din"), (6, "+ta")], [])

    -- -- TODO align negative 0 dur to end as well
    -- equal (run [(7, -5, "seq ktkno")])
    --     (zip (Lists.range_ 3 1) ktkno, [])

    -- Positive means clip the end.
    equal (run [(2, 3, "seq ktkno 1")])
        ([(2, "+ki"), (3, "+ta"), (4, "+ki")], [])
    -- Negative means clip the beginning.
    equal (run [(5, -3, "seq ktkno 1")])
        ([(2, "+ta"), (3, "+ki"), (4, "+nam"), (5, "+thom")], [])
    -- Cycle if longer than needed.
    equal (run [(2, 10, "seq ktkno 1")])
        (zip (Lists.range_ 2 1) (ktkno ++ ktkno), [])
    -- Otherwise dur 0 means stretch.
    equal (run [(2, 10, "seq ktkno 0")])
        (zip (Lists.range_ 2 2) ktkno, [])

    -- hardcoded pattern
    equal (run [(2, 2, "tk")]) ([(2, "+ki"), (3, "+tha")], [])

test_flam :: Test
test_flam = do
    let run = DeriveTest.extract extract . deriveTracks ""
        extract e = (Score.eventStart e, DeriveTest.eAttributes e)
    equal (run [(0, 0, "fl p k")]) ([(0, "+tha"), (0.035, "+ki")], [])
    -- Dispatches to fl call, which accepts flam-dur.
    equal (run [(0, 0, "flam-dur=.1 | q")]) ([(0, "+tha"), (0.1, "+ki")], [])
    equal (run [(0, 0, "Q")]) ([(0, "+thom"), (0.035, "+ki")], [])
    equal (run [(0, 0, "x")]) ([(0, "+tra")], [])

test_strokes :: Test
test_strokes = do
    let run = DeriveTest.extract extract . deriveTracks "" . mkevents
        extract e = (Score.eventStart e, DeriveTest.eAttributes e)
        mkevents cs = [(t, 0, c) | (t, c) <- zip (Lists.range_ 0 1) cs]
    equal (run ["k", "t"]) ([(0, "+ki"), (1, "+ta")], [])
    equal (run ["D", "od"])
        ([(0, "+thom"), (0, "+din"), (1, "+thom"), (1, "+din")], [])
    equal (run ["Kt", "x"]) ([(0, "+thom"), (0, "+tra"), (1, "+tra")], [])

test_tirmanam :: Test
test_tirmanam = do
    let run = DeriveTest.extract extract . deriveTracks " | cancel"
        extract e = (Score.eventStart e, DeriveTest.eAttributes e)
    let tathom = ["+ta", "+thom", "+ta", "+thom", "+ta"]
    stringsLike (snd $ run [(0, 4, "dur=1 | tir t o")])
        ["event dur 4t: karvai would have to be .5t matras"]
    stringsLike (snd $ run [(0, 2, "dur=1 | tir t o")])
        ["would have to stretch karvai to -.5t"]
    equal (run [(0, 5, "dur=1 | tir t o")])
        (zip (Lists.range_ 0 1) tathom, [])
    stringsLike (snd $ run [(0, 10, "dur=1 | tir t o")])
        ["karvai would have to be 3.5t matras"]
    equal (run [(0, 9, "dur=1 | tir t o")])
        (zip [0, 1, 4, 5, 8] tathom, [])
    equal (run [(5, -5, "dur=1 | tir t o")])
        (zip (Lists.range_ 0 1) (tathom ++ ["+thom"]), [])

    stringsLike (snd $ run [(0, 10, "dur=1 | tir t o_p")]) ["expected 9\\*1t"]
    equal (run [(0, 9, "dur=1 | tir t o_p")])
        ( [ (0, "+ta"), (1, "+thom"), (3, "+tha"), (4, "+ta"), (5, "+thom")
          , (7, "+tha"), (8, "+ta")
          ]
        , []
        )

    equal (run [(0, 10, "dur=0 | tir t o")]) (zip [0, 2, 4, 6, 8] tathom, [])
    equal (run [(10, -10, "dur=0 | tir t o")])
        (zip [0, 2, 4, 6, 8, 10] (tathom ++ ["+thom"]), [])

    -- nam is cancelled by the final thom.
    equal (run [(5, -5, "dur=1 | tir t o"), (5, 0, "n"), (6, 0, "d")])
        (zip (Lists.range_ 0 1) (tathom ++ ["+thom", "+din"]), [])

test_stretch_karvai :: Test
test_stretch_karvai = do
    let f seq karvai matra event =
            Mridangam.stretchKarvai (Mridangam.parseSequence seq)
            (Mridangam.parseSequence karvai) matra event
    -- sequence is 10, karvai is 1
    leftLike (f "+kn+k_+u_k" "D" 1 16) "would have to stretch karvai"
    equal (f "+kn+k_+u_k" "D" 1 32) (Right [(1, Mridangam.Stroke 'D')])
    leftLike (f "+kn+k_+u_k" "D_" 1 32) "expected 34\\*1"
    equal (f "+kn+k_+u_k" "D_" 1 34)
        (Right [(1, Mridangam.Stroke 'D'), (1, Mridangam.Rest)])

test_pattern :: Test
test_pattern = do
    let run = DeriveTest.extract extract . deriveTracks ""
        extract e = (Score.eventStart e, DeriveTest.eAttributes e)
    equal (run [(2, 5, "pat 5")]) (zip (Lists.range_ 2 1) ktkno, [])
    equal (run [(2, 5, "var=f567-1 | pat 5")])
        ([(2, "+ki"), (3, "+ta"), (4, "+ki"), (5, "+ki"), (5.5, "+ta"),
            (6, "+thom")], [])

    -- infer
    stringsLike (snd $ run [(0, 5, "pat _")]) ["can't infer"]
    equal (run [(0, 5, "dur=1 | pat _")]) (zip (Lists.range_ 0 1) ktkno, [])
    equal (run [(0, 6, "dur=1 | pat _")]) (zip [0, 1, 3, 4, 5] ktkno, [])

ktkno :: [Text]
ktkno = ["+ki", "+ta", "+ki", "+nam", "+thom"]

deriveTracks :: Text -> [UiTest.EventSpec] -> Derive.Result
deriveTracks title notes = DeriveTest.deriveTracksSetup withSynth
    ("import india.mridangam" <> title) [(">m", notes)]

withSynth :: DeriveTest.Setup
withSynth =
    DeriveTest.withSynthsSimple [("m", "kontakt/mridangam-d")] [Kontakt.synth]
