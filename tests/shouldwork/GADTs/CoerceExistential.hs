{-# LANGUAGE GADTs #-}
-- | A constructor with an existential type variable and a class constraint is
-- coerced to another type, and then matched on.
module CoerceExistential where

import Clash.Explicit.Prelude
import Clash.Explicit.Testbench
import Data.Coerce (coerce)

data Some f where
  Some :: forall f n. KnownNat n => f n -> Bool -> Some f

newtype Wrapped n = Wrapped (Unsigned n)

widen :: Some Wrapped -> Unsigned 8
widen (Some (Wrapped x) up)
  | up = resize x + 1
  | otherwise = resize x
{-# OPAQUE widen #-}

topEntity :: Unsigned 5 -> Bool -> Unsigned 8
topEntity x up = widen (coerce (Some x up))
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst ((31, True) :> (7, False) :> Nil)
  expectedOutput = outputVerifier' clk rst (32 :> 7 :> Nil)
  done = expectedOutput (fmap (uncurry topEntity) testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
