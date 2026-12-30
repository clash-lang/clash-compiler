-- | The evaluator had no rules for @.&.@, @.|.@, @xor@ and 'testBit' on a
-- 'Natural', and there is no HDL for them either.
module BitwiseNatural where

import Clash.Prelude
import Clash.Explicit.Testbench

import Numeric.Natural (Natural)

masks :: Vec 3 Natural
masks = 1 :> 12 :> 9 :> Nil

lowBits :: SNat n -> Unsigned 80 -> Unsigned 80
lowBits n x = x + fromIntegral (snatToNatural n .&. 7)
{-# INLINE lowBits #-}

topEntity :: Unsigned 80 -> Vec 6 (Unsigned 80)
topEntity x =
     lowBits (SNat @(2 ^ 70 + 9)) (lowBits d14 x)
  :> x + fromIntegral (foldr (.|.) 0 masks)
  :> x + fromIntegral (foldr (.|.) (natToNatural @(2 ^ 70)) masks)
  :> x + fromIntegral (fold xor masks)
  :> (if testBit (fold (+) masks) 1 then x else 0)
  :> (if testBit (fold (+) masks) 70 then x else 0)
  :> Nil
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (1 :> Nil)
  expectedOutput = outputVerifier' clk rst
    ((8 :> 14 :> 1180591620717411303438 :> 5 :> 1 :> 0 :> Nil) :> Nil)
  done = expectedOutput (topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
