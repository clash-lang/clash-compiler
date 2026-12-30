-- | Clash generated an assignment for an input of 'mealyIO' without any bits.
module ZeroWidthInput where

import Clash.Explicit.Prelude
import Clash.Explicit.SimIO
import Clash.Explicit.Testbench

step :: Reg (Unsigned 8) -> () -> SimIO (Unsigned 8)
step r () = do
  old <- readReg r
  writeReg r (old + 1)
  pure (old `div` 2)

topEntity :: Clock System -> Signal System (Unsigned 8)
topEntity clk = mealyIO clk step (reg 2) (pure ())
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  expectedOutput = outputVerifier' clk rst (1 :> 2 :> 2 :> 3 :> Nil)
  done = expectedOutput (topEntity clk)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
