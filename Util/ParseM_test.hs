-- Copyright 2022 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

module Util.ParseM_test where
import qualified Data.Set as Set
import qualified Text.Megaparsec as P

import qualified Util.ParseM as ParseM

import           Global
import           Util.Test


test_errorBundle :: Test
test_errorBundle = do
    match (render multiple "") "fname:1:1:*fname:1:1:*"
    match (render multiToken "abcde") "fname:1:1:*^^^*"
    where
    render parser input = case ParseM.parseE "fname" parser input of
        Left bundle -> ParseM.showError $ ParseM.fromMegaparsec bundle
        Right _ -> "parser unexpectedly succeeded"
    multiple = do
        P.registerFailure Nothing Set.empty
        P.registerFailure Nothing Set.empty
    multiToken = P.failure (Just $ P.Tokens ('a' :| "bc")) Set.empty
