-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt
module Derive.JScore.Transform_test where
import qualified Data.Text as Text

import qualified Util.Test.Testing as Testing
import qualified Derive.JScore.Parse as Parse
import qualified Derive.JScore.T as T
import qualified Derive.JScore.Transform as Transform

import           Global
import           Util.Test.Global


test_dropUntilSection :: Test
test_dropUntilSection = do
    let f section irama = extract . Transform.dropUntilSection section irama
            . Testing.expectRight . Parse.parseScore . Text.unlines
        -- The balungan's sections, and each block's gatra.
        extract (T.Score tops) = concat
            [ case top of
                T.ToplevelBalungan (T.Balungan sections) -> map fst sections
                T.BlockDefinition block ->
                    [mconcatMap pretty (T.gatraNotes (T.blockGatra block))]
                T.ToplevelMeta {} -> []
                T.ToplevelOrder {} -> []
            | (_, top) <- tops
            ]
        score =
            [ "balungan [ >ompak 1235 >ngelik 5321 ]"
            , "%instrument = gender-barung"
            , "%irama = tanggung", "%section = ompak", "1111"
            , "%irama = dadi", "2222"
            , "%section = ngelik", "3333"
            , "%instrument = gender-panerus"
            , "%irama = tanggung", "%section = ompak", "4444"
            , "%irama = dadi", "5555"
            ]
    equal (f "ompak" Nothing score)
        ["ompak", "ngelik", "1111", "2222", "3333", "4444", "5555"]
    -- Each instrument starts at the section, and continues after it.
    equal (f "ompak" (Just T.Dadi) score)
        ["ompak", "ngelik", "2222", "3333", "5555"]
    equal (f "ngelik" Nothing score) ["ngelik", "3333"]
    equal (f "ngelik" (Just T.Tanggung) score) ["ngelik"]
