-- | The evaluator had no rule for the function that compares two numbers of more
-- than 64 bits, and there is no HDL for that function either.
module BigConstantCompare where

import Clash.Prelude
import Clash.Explicit.Testbench

topEntity :: Unsigned 8 -> Vec 4 (Unsigned 8)
topEntity x =
     (if natToInteger @(2 ^ 255 - 19) < natToInteger @(2 ^ 256 - 189) then x else 0)
  :> (if natToInteger @(2 ^ 70) >= natToInteger @(2 ^ 71) then x else 1)
  :> (case compare (natToNatural @(2 ^ 70)) (natToNatural @(2 ^ 70)) of
        LT -> 2
        EQ -> x
        GT -> 3)
  :> truncateB (fromIntegral (max (natToNatural @(2 ^ 70)) (natToNatural @(2 ^ 70 + 1))) :: Unsigned 80)
  :> Nil
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (9 :> 14 :> Nil)
  expectedOutput = outputVerifier' clk rst ((9 :> 1 :> 9 :> 1 :> Nil) :> (14 :> 1 :> 14 :> 1 :> Nil) :> Nil)
  done = expectedOutput (topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
