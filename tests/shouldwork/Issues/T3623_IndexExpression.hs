-- | Clash uses a variable for the computed index of a vector, and for an operation
-- that is resized. It assigned them with @assign@, which can't be used in an
-- @always@ block.
module T3623_IndexExpression where

import Clash.Explicit.Prelude
import Clash.Explicit.SimIO
import Clash.Explicit.Testbench

step :: Reg (Vec 8 (Unsigned 8)) -> Unsigned 8 -> SimIO (Unsigned 16)
step r i = do
  table <- readReg r
  pure (resize (i + table !! (i + 2)))

topEntity ::
  Clock System -> Signal System (Unsigned 8) -> Signal System (Unsigned 16)
topEntity clk = mealyIO clk step (reg table)
 where
  table = 10 :> 20 :> 30 :> 255 :> 100 :> 60 :> 70 :> 80 :> Nil
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (1 :> 0 :> 3 :> 2 :> 5 :> Nil)
  expectedOutput = outputVerifier' clk rst (0 :> 30 :> 63 :> 102 :> 85 :> Nil)
  done = expectedOutput (topEntity clk testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
