-- | Clash couldn't take apart the initial state of 'mealyIO' if it had files in a
-- nested tuple or in a vector.
module NestedState where

import Clash.Explicit.Prelude
import Clash.Explicit.SimIO
import Clash.Explicit.Testbench

type State = (File, (Vec 2 File, Unsigned 8))

initial :: SimIO State
initial = do
  a <- openFile "/dev/null" "w"
  b <- openFile "/dev/null" "w"
  c <- openFile "/dev/null" "w"
  pure (a, (b :> c :> Nil, 3))

step :: State -> Unsigned 8 -> SimIO (Unsigned 8)
step (a, (b :> c :> Nil, k)) i = do
  flush a
  flush b
  flush c
  pure (i + k)

topEntity ::
  Clock System -> Signal System (Unsigned 8) -> Signal System (Unsigned 8)
topEntity clk = mealyIO clk step initial
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (1 :> 5 :> Nil)
  expectedOutput = outputVerifier' clk rst (4 :> 8 :> Nil)
  done = expectedOutput (topEntity clk testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
