-- | 'fmap' and '<*>' on 'SimIO' couldn't be translated. All actions have to be
-- executed exactly once, however the function uses their results.
module Fmap where

import Clash.Explicit.Prelude
import Clash.Explicit.SimIO
import Clash.Explicit.Testbench

-- Write a new value, and return the old one
swap :: Reg (Unsigned 8) -> Unsigned 8 -> SimIO (Unsigned 8)
swap r new = do
  old <- readReg r
  writeReg r new
  pure old

step :: Reg (Unsigned 8) -> Unsigned 8 -> SimIO (Unsigned 8)
step r i = do
  a <- fmap (\x -> x * x) (swap r i)
  d <- (if i > 1 then pure 3 else swap r 9) <* writeReg r (i + 2)
  b <- (\x _ -> x + i) <$> readReg r <*> swap r (i + 7)
  c <- (-) <$> (readReg r <* writeReg r a) <*> readReg r
  _ <- 5 <$ swap r (b + c)
  writeReg r (a + 1) *> pure (a + b + c + d)

topEntity ::
  Clock System -> Signal System (Unsigned 8) -> Signal System (Unsigned 8)
topEntity clk = mealyIO clk step (reg 1)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (1 :> 5 :> 2 :> Nil)
  expectedOutput = outputVerifier' clk rst (13 :> 27 :> 18 :> Nil)
  done = expectedOutput (topEntity clk testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
