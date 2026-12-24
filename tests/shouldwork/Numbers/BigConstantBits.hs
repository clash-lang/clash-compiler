-- | The evaluator had no rules for functions that make a 'Natural' of more than 64
-- bits by changing a bit, and there is no HDL for them either.
module BigConstantBits where

import Clash.Prelude
import Clash.Explicit.Testbench

import Numeric.Natural (Natural)

topEntity :: Unsigned 80 -> Vec 7 (Unsigned 80)
topEntity x =
     x + fromIntegral (setBit n 3)
  :> x + fromIntegral (clearBit n 70)
  :> x + fromIntegral (complementBit n 72)
  :> x + fromIntegral (complementBit n 0)
  :> x + fromIntegral (setBit (natToNatural @5) 64)
  :> x + fromIntegral (complementBit (natToNatural @0) 64)
  :> x + fromIntegral (n + bit 70)
  :> Nil
 where
  n = natToNatural @(2 ^ 70 + 1) :: Natural
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (1 :> Nil)
  expectedOutput = outputVerifier' clk rst
    ((1180591620717411303434 :> 2 :> 5902958103587056517122 :> 1180591620717411303425 :> 18446744073709551622
      :> 18446744073709551617 :> 2361183241434822606850 :> Nil) :> Nil)
  done = expectedOutput (topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
