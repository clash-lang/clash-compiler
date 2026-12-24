-- | The alternatives of a case-expression in 'SimIO' referred to pattern variables
-- that weren't declared in the HDL.
module PatternVariable where

import Clash.Explicit.Prelude
import Clash.Explicit.SimIO
import Clash.Explicit.Testbench

step :: Reg (Unsigned 8) -> Maybe (Unsigned 8) -> SimIO (Unsigned 8)
step r m = do
  old <- readReg r
  new <- case m of
    Just x -> do
      writeReg r x
      pure x
    Nothing -> pure 100
  pure (old + new)

topEntity ::
  Clock System ->
  Signal System (Maybe (Unsigned 8)) ->
  Signal System (Unsigned 8)
topEntity clk = mealyIO clk step (reg 1)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (Just 1 :> Nothing :> Just 5 :> Just 2 :> Nil)
  expectedOutput = outputVerifier' clk rst (2 :> 101 :> 6 :> 7 :> Nil)
  done = expectedOutput (topEntity clk testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
