-- | The second argument of @f@ is @g y@ in both alternatives. DEC lifts @g x@
-- out of the first alternative, so the lifted @f@ should not get the lifted @g@
-- as its second argument there.
module T3613b where

import Clash.Prelude
import Clash.Explicit.Testbench

f :: Unsigned 8 -> Unsigned 8 -> Unsigned 8
f a b = a * 2 + b
{-# OPAQUE f #-}

g :: Unsigned 8 -> Unsigned 8
g x = x + 1
{-# OPAQUE g #-}

topEntity :: Bool -> Unsigned 8 -> Unsigned 8 -> Unsigned 8 -> Unsigned 8
topEntity b x y z = case b of
  True -> f (g x) (g y)
  False -> f z (g y)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput =
    stimuliGenerator clk rst
      ((True, 1, 9, 3) :> (False, 1, 9, 3) :> (True, 100, 200, 3) :> (False, 100, 200, 3) :> Nil)
  expectedOutput =
    outputVerifier' clk rst (14 :> 16 :> 147 :> 207 :> Nil)
  done = expectedOutput (fmap (\(b, x, y, z) -> topEntity b x y z) testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
