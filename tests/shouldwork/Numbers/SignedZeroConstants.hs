-- | The evaluator failed on constants of type @Signed 0@ with "Negative exponent"
-- ('minBound' and 'maxBound') or "arithmetic overflow" ('resize').
module SignedZeroConstants where

import Clash.Prelude
import Clash.Explicit.Testbench

saturate :: forall n. KnownNat n => Signed (n + 1) -> Signed n
saturate x
  | x > extend (maxBound :: Signed n) = maxBound
  | x < extend (minBound :: Signed n) = minBound
  | otherwise = truncateB x

offset :: forall n. KnownNat n => SNat n -> Signed (n + 4) -> Signed (n + 4)
offset SNat x = x + extend (resize (5 :: Signed 8) :: Signed n)

topEntity :: Signed 4 -> Signed 4
topEntity x = offset d0 x + extend (saturate (truncateB x :: Signed 1))
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (3 :> -4 :> Nil)
  expectedOutput = outputVerifier' clk rst (3 :> -4 :> Nil)
  done = expectedOutput (topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
