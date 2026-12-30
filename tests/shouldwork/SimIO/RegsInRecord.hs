-- | A record with a single field and a vector of length one aren't split, but
-- reading from and writing to their registers must not copy them either.
module RegsInRecord where

import Clash.Explicit.Prelude
import Clash.Explicit.SimIO
import Clash.Explicit.Testbench

data Counter = Counter { count :: Reg (Unsigned 8) }

type State = (Counter, Vec 1 (Reg (Unsigned 8)))

regWith :: Unsigned 8 -> SimIO (Reg (Unsigned 8), Unsigned 8)
regWith n = do
  r <- reg 0
  writeReg r n
  pure (r, n)

initial :: SimIO State
initial = do
  (a, n) <- (\(r, x) -> (r, x + 1)) <$> regWith 2
  b <- reg (n - 1)
  pure (Counter a, b :> Nil)

step :: State -> Unsigned 8 -> SimIO (Unsigned 8)
step (counter, regs) i = do
  n <- readReg (count counter)
  m <- readReg (head regs)
  writeReg (count counter) m
  writeReg (head regs) (n + m + i)
  pure n

topEntity ::
  Clock System -> Signal System (Unsigned 8) -> Signal System (Unsigned 8)
topEntity clk = mealyIO clk step initial
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (0 :> 0 :> 5 :> 0 :> 0 :> Nil)
  expectedOutput = outputVerifier' clk rst (2 :> 4 :> 6 :> 10 :> 21 :> Nil)
  done = expectedOutput (topEntity clk testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
