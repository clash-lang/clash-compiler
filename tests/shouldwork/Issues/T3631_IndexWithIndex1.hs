-- | A constant @Index 1@ was taken for a number when used as an index, which
-- made netlist generation fail for (System)Verilog.
module T3631_IndexWithIndex1 where

import Clash.Prelude
import Clash.Explicit.Testbench

topEntity :: Vec 1 (Unsigned 8) -> Index 1 -> Vec 1 (Unsigned 8)
topEntity xs i = map (xs !!) (i :> Nil)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst ((3 :> Nil) :> (200 :> Nil) :> Nil)
  expectedOutput = outputVerifier' clk rst ((3 :> Nil) :> (200 :> Nil) :> Nil)
  done = expectedOutput ((`topEntity` 0) <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
