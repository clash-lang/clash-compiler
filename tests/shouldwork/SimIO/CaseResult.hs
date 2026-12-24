-- | A @case@ as the result of the last action needs local definitions, which
-- Clash couldn't translate. They must be assigned before they are used.
module CaseResult where

import Clash.Explicit.Prelude
import Clash.Explicit.SimIO
import Clash.Explicit.Testbench

step :: Reg (Maybe (Unsigned 8)) -> Unsigned 8 -> SimIO (Unsigned 8)
step r i = do
  old <- readReg r
  writeReg r (if i > 4 then Nothing else Just i)
  new <- readReg r
  pure (case new of
    Nothing -> maybe i (+ i) old
    Just x -> x * 2)

topEntity ::
  Clock System -> Signal System (Unsigned 8) -> Signal System (Unsigned 8)
topEntity clk = mealyIO clk step (reg (Just 3))
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (1 :> 5 :> 2 :> 9 :> 4 :> Nil)
  expectedOutput = outputVerifier' clk rst (2 :> 6 :> 4 :> 11 :> 8 :> Nil)
  done = expectedOutput (topEntity clk testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
