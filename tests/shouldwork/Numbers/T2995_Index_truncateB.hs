module T2995_Index_truncateB where

import Clash.Explicit.Testbench
import Clash.Prelude

-- | 'truncateB' and 'resize' on 'Index' drop the most significant bits. The
-- last field is a constant, so Clash computes it at compile time.
topEntity :: Index 20 -> (Index 10, Index 10, Index 10)
topEntity i = (truncateB i, resize i, truncateB (19 :: Index 20))
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  -- Only inputs whose lower four bits fit in an 'Index 10'
  inputs = $(listToVecTH ([0 .. 9] <> [16 .. 19] :: [Index 20]))
  outputs = $(listToVecTH ([0 .. 9] <> [0 .. 3] :: [Index 10]))
  testInput = stimuliGenerator clk rst inputs
  expectedOutput = outputVerifier' clk rst (map (\o -> (o, o, 3)) outputs)
  done = expectedOutput (topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
