-- | With @-g@, 'mealyIO' couldn't be translated: Clash didn't look through the
-- source locations that GHC adds to the lambdas of the step function.
module DebugInfo where

import Clash.Explicit.Prelude
import Clash.Explicit.SimIO
import Clash.Explicit.Testbench

step :: Reg (Unsigned 8) -> Unsigned 8 -> SimIO (Unsigned 8)
step r i = do
  old <- readReg r
  if i > 4 then writeReg r (old + i) else writeReg r i
  (+) <$> readReg r <*> pure (i * 2)

topEntity ::
  Clock System -> Signal System (Unsigned 8) -> Signal System (Unsigned 8)
topEntity clk = mealyIO clk step (reg 1)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (1 :> 5 :> 2 :> Nil)
  expectedOutput = outputVerifier' clk rst (3 :> 16 :> 6 :> Nil)
  done = expectedOutput (topEntity clk testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
