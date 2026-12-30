-- | The registers in the tuple were copied before every step, so all writes were
-- lost.
module RegsInTuple where

import Clash.Explicit.Prelude
import Clash.Explicit.SimIO
import Clash.Explicit.Testbench

type State = (Reg (Unsigned 8), (Reg (Unsigned 8), Unsigned 8))

-- An action can also return a register in a tuple
regWith :: Unsigned 8 -> SimIO (Reg (Unsigned 8), Unsigned 8)
regWith n = do
  r <- reg 0
  writeReg r n
  pure (r, n)

initial :: SimIO State
initial = do
  (a, n) <- regWith 2
  b <- reg n
  pure (a, (b, 1))

step :: State -> Unsigned 8 -> SimIO (Unsigned 8)
step (a, rest) i = do
  n <- readReg a
  m <- readReg (fst rest)
  writeReg a m
  writeReg (fst rest) (n + m + i + snd rest)
  pure n

topEntity ::
  Clock System -> Signal System (Unsigned 8) -> Signal System (Unsigned 8)
topEntity clk = mealyIO clk step initial
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (0 :> 0 :> 5 :> 0 :> 0 :> Nil)
  expectedOutput = outputVerifier' clk rst (2 :> 5 :> 8 :> 14 :> 28 :> Nil)
  done = expectedOutput (topEntity clk testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
