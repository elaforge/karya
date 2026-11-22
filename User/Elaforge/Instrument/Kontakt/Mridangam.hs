-- Copyright 2015 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

-- | Mridangam patch.
module User.Elaforge.Instrument.Kontakt.Mridangam where
import qualified Data.Map as Map

import qualified Cmd.Instrument.CUtil as CUtil
import qualified Cmd.Instrument.Drums as Drums
import qualified Cmd.Instrument.MidiInst as MidiInst
import qualified Cmd.Instrument.Mridangam as M

import qualified Derive.Attrs as Attrs
import qualified Midi.Key as Key
import qualified Midi.Key2 as Key2
import qualified Midi.Midi as Midi

import qualified Perform.Midi.Patch as Patch
import qualified Perform.NN as NN
import qualified User.Elaforge.Instrument.Kontakt.Util as Util

import Global


patches :: [MidiInst.Patch]
patches =
    [ code NN.d4 $ patch "mridangam-d" strokesD
    , code NN.g4 $ patch "mridangam-g" strokesG
    , code NN.g4 $ patch "mridangam-old" pitchedStrokesOld
    ]
    where
    patch name strokes = CUtil.pitchedDrumPatch strokes $
        MidiInst.namedPatch (-24, 24) name []
    code naturalNn = MidiInst.code
        #= M.code CUtil.MidiThru naturalNn Nothing

strokesD, strokesG :: CUtil.PitchedStrokes
(strokesD, _unmappedStrokesD) = makeStrokes Key.gs3 Key.d4
(strokesG, _unmappedStrokesG) = makeStrokes Key.d4 Key.g4
    -- The root note is the bottom of the pitch range, and the natural pitch
    -- is the natural pitch of the instrument, which matches 'code'.

makeStrokes :: Midi.Key -> Midi.Key
    -> (CUtil.PitchedStrokes, ([Drums.Stroke], [Attrs.Attributes]))
makeStrokes rootNn naturalNn = CUtil.drumPitchedStrokes M.allStrokes $
    CUtil.makeCcKeymap pitched
        [ [M.tha]
        , [M.thom, M.thom <> Attrs.low, M.thom <> Attrs.up, M.thom <> Attrs.dry]
        , [M.ki]
        , [M.ta]
        , [M.nam]
        , [M.din]
        , [M.arai <> M.chapu, M.muru <> M.chapu]
        , [M.kin, M.dim]
        , [M.tan]
        ]
    where
    pitched = Patch.Pitched
        { pitchedLow = Key2.c_1
        , pitchedHigh = Key2.b_1
        , pitchedBaseNn = rootNn
        , pitchedNaturalKey = naturalNn - rootNn
        }

writeKsp :: IO ()
writeKsp = mapM_ (uncurry Util.write)
    -- Util.drumMuteKsp ignores the root pitch so I don't need to worry about
    -- 'strokesG'.
    [ ( "mridangam.ksp.txt"
      , Util.drumMuteKsp "mridangam" strokesD M.stops
      )
    , ( "mridangam-old.ksp.txt"
      , Util.drumMuteKsp "mridangam" pitchedStrokesOld M.stops
      )
    ]

pitchedStrokesOld :: CUtil.PitchedStrokes
(pitchedStrokesOld, _pitchedStrokesOld) =
    CUtil.drumPitchedStrokes M.allStrokes $ Map.fromList $ map make
    -- left
    [ (M.tha, (Key.g_1, Key.e0))
    , (M.thom, (Key.g0, Key.e1))
    , (M.thom <> Attrs.staccato, (Key.g1, Key.e2))
    -- right
    , (M.ki, (Key.g2, Key.e3))
    , (M.ta, (Key.g3, Key.e4))
    , (M.nam, (Key.g4, Key.e5))
    , (M.din, (Key.g5, Key.e6))
    , (M.din <> Attrs.v2, (Key.g6, Key.e7))
    , (M.dim, (Key.g7, Key.e8))
    , (M.arai <> M.chapu, (Key.g8, Key.e9))
    , (M.muru <> M.chapu, (Key.g9, Key.g9))
    ]
    where
    make (attrs, (low, high)) = (attrs, ([], pitched))
        where
        pitched = Patch.Pitched
            { pitchedLow = low
            , pitchedHigh = high
            , pitchedBaseNn = Key.e4
            , pitchedNaturalKey = Key.g4 - Key.e4
            }
