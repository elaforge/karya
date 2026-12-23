-- Copyright 2024 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt
module Derive.JScore.Parse_test where
import qualified Data.Text as Text
import qualified Data.Text.IO as Text.IO

import qualified Derive.JScore.Parse as Parse

import           Global
import           Util.Test.Global


everythingScore :: Text
everythingScore =
    "%irama = tanggung\n\
    \%instrument = gender-barung -- comment\n\
    \balungan [\n\
    \    >buko 1235 5321\n\
    \    >ompak 5555^ 1111)\n\
    \]\n\
    \3231^ dualolo cilik 1/2 <-buko [\n\
    \    > '5653 | .6.56.1.\n\
    \    >  .12_ | 6.2.321.\n\
    \]\n\
    \'1235 ranbatan -- comment\n\
    \1235) tumurun gede -- comment\n"

test_roundtrip :: Test
test_roundtrip = do
    let trip = fmap Parse.unparse . Parse.parseScore
    rightEqual (trip "5321 -- seleh 1\n3216 -- seleh 6\n") "5321\n3216\n"
    rightEqual (trip "%piece = b") "%piece = b\n"
    rightEqual (trip "1235 [ > 5 6/. _ ]") "1235 [ > 5 6/. _ ]\n"
    rightEqual (trip "1235 gantung-2 seleh-5") "1235 gantung-2 seleh-5\n"
    let normalized = trip everythingScore
    -- Ensure there are no missing elements.
    rightEqual (Text.words <$> normalized) $
        Text.words (stripComments everythingScore)
    rightEqual (const () <$> normalized) ()
    equal normalized (trip =<< normalized)
    Text.IO.putStrLn $ either id id normalized

stripComments :: Text -> Text
stripComments = Text.unlines . map (fst . Text.breakOn "--") . Text.lines
