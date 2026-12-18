-- Copyright 2020 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

module Synth.Sampler.Patch.Lib.Util_test where
import qualified Util.Lists as Lists
import qualified Synth.Lib.AUtil as AUtil
import qualified Synth.Sampler.Patch.Lib.Util as Util
import qualified Synth.Shared.Control as Control
import qualified Synth.Shared.Note as Note
import qualified Synth.Shared.Signal as Signal

import           Util.Test


test_dynEnvelope :: Test
test_dynEnvelope = do
    let f = Signal.toPairs . Util.dynEnvelope 1 . dynNote
    -- The dyn until the end of the note, then a release to 0.
    equal (take 2 (f [(0, 1), (100, 1)])) [(0, 1), (8, 1)]
    equal (take 2 (f [(4, 0), (8, 0.5)])) [(4, 0), (8, 0.5)]
    equal (Lists.last (f [(4, 0), (8, 0.5)])) (Just (9, 0))
    -- The release falls at a constant rate in dB, so it's at -48dB halfway.
    equalf 0.0001
        (Signal.at (Util.dynEnvelope 1 (dynNote [(0, 1)])) 8.5)
        (AUtil.dbToDyn (-48))

test_dynamic :: Test
test_dynamic = do
    let f dyn = Util.dynamic dynVal $ dynNote [(0, dyn)]
        dynVal = \case
            Util.PP -> (0.25, (-12, 12))
            Util.MP -> (0.5, (0, 0))
            Util.MF -> (0.75, (0, 0))
            Util.FF -> (1, (-12, 12))
    -- -12dB is half the dyn.
    equal (f 0) (Util.PP, AUtil.dbToDyn (-12))
    equal (f 0.24) (Util.PP, AUtil.dbToDyn 11.04)
    equal (f 0.25) (Util.MP, 1)
    equal (f 1) (Util.FF, AUtil.dbToDyn 12)

dynNote :: [(Signal.X, Signal.Y)] -> Note.Note
dynNote dyn = Note.withControl Control.dynamic (Signal.fromPairs dyn) $
    Note.testNote 4 4

test_dynamicAutoScale :: Test
test_dynamicAutoScale = do
    let f (low, high) =
            map (Util.dynamicAutoScale (low, high)) [low, (low+high) / 2, high]
    equal (f (0, 1)) [0, 0.5, 1]
    -- sample covers half the range, so it's only modified by 0.5.
    equal (f (0, 0.5)) [0.25, 0.5, 0.75]
    equal (f (0.5, 1)) [0.25, 0.5, 0.75]
    equal (f (1, 1)) [0.5, 0.5, 0.5]
