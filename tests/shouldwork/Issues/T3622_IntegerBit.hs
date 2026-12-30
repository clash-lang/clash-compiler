-- | The template of 'bit' on 'Integer' was @1 << n@. That @1@ is 32 bits wide in
-- (System)Verilog, and has no width at all in a concatenation.
module T3622_IntegerBit where

import Clash.Explicit.Testbench
import Clash.Prelude

integerBit :: Unsigned 6 -> Signed 8 -> (Integer, Signed 8)
integerBit n s = (bit (fromIntegral n), s)
{-# OPAQUE integerBit #-}

topEntity ::
  Unsigned 6 ->
  Signed 8 ->
  ((Signed 64, Signed 8), (Signed 64, Signed 64))
topEntity n s = ((fromInteger a, b), (fromInteger q, fromInteger r))
 where
  (a, b) = integerBit n s
  (q, r) = bit (fromIntegral n) `quotRem` (toInteger s + 200)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst
    ((0, 1) :> (40, -100) :> (62, 127) :> Nil)
  expectedOutput = outputVerifier' clk rst
    $  ((1, 1), (0, 1))
    :> ((1099511627776, -100), (10995116277, 76))
    :> ((4611686018427387904, 127), (14103015346872745, 289))
    :> Nil
  done = expectedOutput (uncurry topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
