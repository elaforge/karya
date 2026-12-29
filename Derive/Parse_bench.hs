-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

-- | Benchmark tracklang parsing on the event text from real scores.
module Derive.Parse_bench where
import qualified Data.Map as Map
import qualified Data.Set as Set
import qualified Data.Text as Text

import qualified Util.Test.Bench as Bench
import qualified Derive.DeriveSaved as DeriveSaved
import qualified Derive.DeriveT as DeriveT
import qualified Derive.Expr as Expr
import qualified Derive.Parse as Parse

import qualified Ui.Event as Event
import qualified Ui.Events as Events
import qualified Ui.Track as Track
import qualified Ui.Ui as Ui

import           Global


-- | The same scores as tools/timing/all.
scores :: [FilePath]
scores =
    [ "save/complete/wayang/p1"
    , "save/complete/wayang/cerucuk-punyah.state"
    , "save/complete/bloom"
    , "save/complete/hex"
    , "save/complete/viola-sonata"
    , "save/complete/squart/6"
    ]

-- | Parse each distinct event text once, without the memo table, since that's
-- what 'Derive.Parse.parseExpr' costs in a derive.
bench_parse_events :: IO ()
bench_parse_events = do
    corpus <- Bench.force loadCorpus
    putStrLn $ "distinct event texts: " <> show (length corpus)
    Bench.bench "parse" $
        Bench.nf (map (either (const 0) exprSize . Parse.parseExprRaw))
            corpus

-- | Walk the whole expression, so the parse is fully evaluated.  Expr has no
-- NFData instance.
exprSize :: DeriveT.Expr -> Int
exprSize = sum . fmap callSize
    where
    callSize (Expr.Call (Expr.Symbol sym) terms) =
        Text.length sym + sum (map termSize terms)
    termSize (Expr.ValCall call) = callSize call
    termSize (Expr.Literal val) = val `seq` 1

loadCorpus :: IO [Text]
loadCorpus = do
    cmdConfig <- DeriveSaved.loadCmdConfig
    states <- forM scores $ \score ->
        either (errorIO . (("load " <> txt score <> ": ") <>)) (pure . fst)
            =<< DeriveSaved.loadScore cmdConfig score
    pure $ Set.toList $ Set.fromList $ concatMap eventTexts states

eventTexts :: Ui.State -> [Text]
eventTexts =
    filter (not . Text.null) . map Event.text
    . concatMap (Events.ascending . Track.trackEvents) . Map.elems
    . Ui.stateTracks
