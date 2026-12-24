-- | A @case@ with more than one alternative as an argument of an action failed
-- with "Forced to evaluate unexpected function argument".
module CaseArgument where

import Clash.Explicit.Prelude
import Clash.Explicit.SimIO
import Clash.Explicit.Testbench

step :: Reg (Unsigned 8) -> Unsigned 8 -> SimIO (Unsigned 8)
step r i = do
  old <- readReg r
  writeReg r (if old > 10 then 0 else old + i)
  pure old

topEntity ::
  Clock System -> Signal System (Unsigned 8) -> Signal System (Unsigned 8)
topEntity clk = mealyIO clk step (reg 3)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (0 :> 5 :> 2 :> 9 :> 4 :> 1 :> Nil)
  expectedOutput = outputVerifier' clk rst (3 :> 3 :> 8 :> 10 :> 19 :> 0 :> Nil)
  done = expectedOutput (topEntity clk testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
