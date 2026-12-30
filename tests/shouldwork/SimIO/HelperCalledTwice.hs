-- | The variables of @scale@ were declared twice under the same name.
module HelperCalledTwice where

import Clash.Explicit.Prelude
import Clash.Explicit.SimIO
import Clash.Explicit.Testbench

scale :: Reg (Unsigned 8) -> Unsigned 8 -> SimIO (Unsigned 8)
scale r k = do
  old <- readReg r
  writeReg r (old * k)
  return (k + 1)

step :: Reg (Unsigned 8) -> Unsigned 8 -> SimIO (Unsigned 8)
step r i = do
  a <- scale r (i * 3)
  scale r (a * 5)

topEntity ::
  Clock System -> Signal System (Unsigned 8) -> Signal System (Unsigned 8)
topEntity clk = mealyIO clk step (reg 3)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (1 :> 5 :> 2 :> Nil)
  expectedOutput = outputVerifier' clk rst (21 :> 81 :> 36 :> Nil)
  done = expectedOutput (topEntity clk testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
