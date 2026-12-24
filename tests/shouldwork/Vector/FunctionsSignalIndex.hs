-- | Clash replaces '!!' and 'replace' on a vector of functions by comparisons
-- of the index with literals. It used the constructor of 'Signal' instead of
-- the one of 'Int' for these literals if the index was a @Signal dom Int@.
module FunctionsSignalIndex where

import Clash.Prelude
import Clash.Explicit.Testbench

topEntity :: Signal System Int -> Signal System (Unsigned 8, Unsigned 8)
topEntity i = (\n -> ((fs !! n) 3, head (replace n (+ 5) fs) 3)) <$> i
 where
  fs = (+ 1) :> (* 2) :> Nil :: Vec 2 (Unsigned 8 -> Unsigned 8)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (0 :> 1 :> Nil)
  expectedOutput = outputVerifier' clk rst ((4, 8) :> (6, 4) :> Nil)
  done = expectedOutput (topEntity testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
