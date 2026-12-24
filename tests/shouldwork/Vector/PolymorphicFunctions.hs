{-# LANGUAGE RankNTypes #-}

-- | Clash looks through the newtype, so 'last' and '!!' are applied to the type
-- argument of the selected function too. 'reducePrim' did not expect that.
module PolymorphicFunctions where

import Clash.Prelude
import Clash.Explicit.Testbench

newtype Op = Op (forall n. KnownNat n => Unsigned n -> Unsigned n -> Unsigned n)

ops :: Vec 3 Op
ops = Op (+) :> Op (*) :> Op xor :> Nil

topEntity :: Index 3 -> Unsigned 8 -> (Unsigned 8, Unsigned 8)
topEntity i a = (case last ops of Op f -> f a 3, case ops !! i of Op f -> f a 3)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst ((0, 5) :> (1, 5) :> (2, 5) :> Nil)
  expectedOutput = outputVerifier' clk rst ((6, 8) :> (6, 15) :> (6, 6) :> Nil)
  done = expectedOutput (uncurry topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
