-- Copyright 2016 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

module User.Elaforge.Instrument.Kontakt.Mridangam_test where
import qualified Util.Log as Log
import qualified Util.Lists as Lists
import qualified Derive.Derive as Derive
import qualified Derive.DeriveTest as DeriveTest
import qualified Midi.Key as Key
import qualified Midi.Midi as Midi
import qualified Perform.Midi.Types as Midi.Types
import qualified Ui.UiConfig as UiConfig
import qualified User.Elaforge.Instrument.Kontakt.KontaktTest as KontaktTest

import           Global
import           Util.Test


test_mridangam :: Test
test_mridangam = do
    let run pitch = KontaktTest.derive allocs ("# = (" <> pitch <> ")")
            . map (((,) ">m") . notes)
        notes ns = [(t, 0, n) | (t, n) <- zip (Lists.range_ 0 1) ns]
    let ((_events, midi), logs) =
            perform $ run "3g#" [["k", "t", "n", "d", "i"]]
    equal logs []
    equal (eKey midi)
        [ Key.fs2, Key.fs3
        , Key.c4, Key.c5
        , Key.c7
        ]

    -- Ensure multiple calls works.  This is already tested in
    -- "Derive.Call_test", but here's another test.
    equal (DeriveTest.extract DeriveTest.eAttributes $ run "3b" [["od"]])
        (["+thom", "+din"], [])

    -- I get ControlChange.
    let ((_events, midi), logs) = perform $ run "3g#" [["n", "d"], ["o/"]]
    equal logs []
    let extract = mapMaybe Midi.channelMessage . DeriveTest.extractMidiMsg
    equal (extract midi)
        -- 102 2 is CUtil.makeCcKeymap setting thom<>up
        [ Midi.ControlChange 102 2, Midi.NoteOn Key.fs1 127
        , Midi.NoteOn Key.c4 127
        , Midi.NoteOff Key.fs1 127, Midi.NoteOff Key.c4 127
        , Midi.NoteOn Key.c5 127, Midi.NoteOff Key.c5 127
        ]

test_mridangam_pitched_strokes :: Test
test_mridangam_pitched_strokes = do
    let extract = first (eKey . snd) . perform
    equal (extract $ derive "# = (4d)" [["k", "n"]]) ([42, 66], [])
    -- No pitch means it defaults.
    equal (extract $ derive "" [["k", "n"]]) ([42, 66], [])
    -- 'n' moves, 'k' doesn't.
    equal (extract $ derive "# = (4e)" [["k", "t", "n"]]) ([42, 54, 68], [])
    -- Only k moves.
    equal (extract $ derive "k-pitch-offset = 1" [["k", "t", "n"]])
        ([43, 54, 66], [])
    -- Everyone moves.
    equal (extract $ derive "pitch-offset = 1" [["k", "t", "n"]])
        ([43, 55, 67], [])
    -- But not if there is an explicit pitch.
    equal (extract $ derive "# = (4d) | pitch-offset = 1" [["k", "t", "n"]])
        ([43, 55, 66], [])

derive :: Text -> [[Text]] -> Derive.Result
derive title =
    KontaktTest.derive allocs title . map (((,) ">m") . notes)
    where notes ns = [(t, 0, n) | (t, n) <- zip (Lists.range_ 0 1) ns]

perform :: Derive.Result
    -> (([Midi.Types.Event], [Midi.WriteMessage]), [Log.Msg])
perform = KontaktTest.perform allocs . Derive.rEvents

allocs :: UiConfig.Allocations
allocs = DeriveTest.simpleAllocs [("m", "kontakt/mridangam-d")]

eKey :: [Midi.WriteMessage] -> [Midi.Key]
eKey msgs = [key | Midi.NoteOn key _ <- eNoteOn msgs]

eNoteOn :: [Midi.WriteMessage] -> [Midi.ChannelMessage]
eNoteOn = mapMaybe Midi.channelMessage . filter Midi.isNoteOn
    . DeriveTest.extractMidiMsg
