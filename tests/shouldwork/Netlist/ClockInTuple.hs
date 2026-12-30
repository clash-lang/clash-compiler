-- | The clock and the signal become separate arguments of @f@, which leaves a
-- let-expression in the argument for the signal. Its variable got the same name
-- in both calls, and that name isn't valid in VHDL.
module ClockInTuple where

import Clash.Explicit.Prelude
import Clash.Explicit.Testbench

f :: (Clock System, Signal System (Unsigned 8)) -> Signal System (Unsigned 8)
f (clk, x) = delay clk enableGen 3 x
{-# OPAQUE f #-}

topEntity ::
  Clock System -> Signal System (Unsigned 8) -> Signal System (Unsigned 8)
topEntity clk x = f (clk, x + 2) + f (clk, x * 3)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (1 :> 2 :> 5 :> Nil)
  expectedOutput = outputVerifier' clk rst (6 :> 6 :> 10 :> 22 :> Nil)
  done = expectedOutput (topEntity clk testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
