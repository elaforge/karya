-- Copyright 2026 Evan Laforge
-- This program is distributed under the terms of the GNU General Public
-- License 3.0, see COPYING or http://www.gnu.org/licenses/gpl-3.0.txt

{- | Micro-benchmarks.

    Benchmarks are functions starting with @bench_@ in modules named
    @*_bench.hs@.  Like tests, they are collected into a generated main,
    build/opt/RunBench, which runs them with "Util.Test.RunTests".  Each
    'bench' call measures one thing and prints a line with the result, which
    tools/timing/bench.py collects into data/prof/timing.
-}
module Util.Test.Bench (
    Benchmarkable, nf, whnf, nfIO, whnfIO
    , bench, force
) where
import qualified Control.DeepSeq as DeepSeq
import qualified Control.Exception as Exception
import qualified Data.Aeson as Aeson
import           Data.Aeson ((.=))
import qualified Data.ByteString.Lazy as ByteString.Lazy
import qualified Data.Text.Encoding as Text.Encoding
import qualified Data.Text.IO as Text.IO

import qualified System.Mem as Mem
import qualified Test.Tasty.Bench as Bench
import           Test.Tasty.Bench (Benchmarkable, nf, whnf, nfIO, whnfIO)

import qualified Util.Test.RunTests as RunTests

import           Global


-- | Measure the benchmark and print the result.  The name should be unique
-- among all benchmarks, since that's how tools/timing/scan.py tells them
-- apart.
bench :: Text -> Benchmarkable -> IO ()
bench name benchmarkable = do
    (cpu, stdev) <- Bench.measureCpuTimeAndStDev timeout (Bench.RelStDev 0.05)
        benchmarkable
    allocated <- allocations cpu benchmarkable
    let json = Aeson.encode $ Aeson.object
            [ "name" .= name
            , "cpu" .= cpu
            , "stdev" .= stdev
            , "allocated" .= allocated
            ]
    Text.IO.putStrLn $ RunTests.metaPrefix <> " bench "
        <> Text.Encoding.decodeUtf8 (ByteString.Lazy.toStrict json)
    where
    timeout = Bench.Timeout (10 * 1000 * 1000) "10s"

-- | Bytes allocated by one run.  This uses the thread's allocation counter,
-- which unlike the RTS stats doesn't need +RTS -T.  The counter is only
-- updated per allocation block, so run for about 0.1s to make that error
-- small.
allocations :: Double -> Benchmarkable -> IO Int
allocations cpu benchmarkable = do
    let times = max 1 (round (0.1 / cpu))
    before <- Mem.getAllocationCounter
    Bench.unBenchmarkable benchmarkable (fromIntegral times)
    after <- Mem.getAllocationCounter
    pure $ fromIntegral (before - after) `div` times

-- | Fully evaluate benchmark setup, so it isn't part of the measurement.
force :: DeepSeq.NFData a => IO a -> IO a
force = (Exception.evaluate . DeepSeq.force =<<)
