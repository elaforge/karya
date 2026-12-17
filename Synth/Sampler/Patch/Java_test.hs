-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

module Synth.Sampler.Patch.Java_test where
import qualified Derive.DeriveTest as DeriveTest
import qualified Synth.Sampler.PatchDb as PatchDb

import           Util.Test


test_character :: Test
test_character = do
    let run title = DeriveTest.extract DeriveTest.eAttributes
            . DeriveTest.deriveTracksSetup withSynth
                ("peking-character = " <> title)
            . (:[]) . (">p",)
        withSynth = DeriveTest.withSynthsIm [("p", "sampler/peking")]
            [PatchDb.synth]
    let notes = [(0, 1, "")]
    equal (run "0" notes) (["+"], [])
    equal (run "1" notes) (["+character"], [])
