-- | '~TYPEL' didn't accept vectors of zero-width elements, which made
-- comparing them fail in netlist generation.
module T3630_EqZeroWidthElements where

import Clash.Prelude
import Clash.Explicit.Testbench

topEntity :: Vec 2 (Index 1) -> Vec 2 (Index 1) -> Bit -> (Bool, Bit)
topEntity a b c = (a == b, c)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (0 :> 1 :> Nil)
  expectedOutput = outputVerifier' clk rst ((True, 0) :> (True, 1) :> Nil)
  done = expectedOutput (topEntity (repeat 0) (repeat 0) <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
