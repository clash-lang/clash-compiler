-- | DEC copies the subject @g x@ into the lifted @f@ and @g@. Those copies
-- should stay @g x@, and not become the @g@ that is lifted out of the
-- alternatives.
module T3613c where

import Clash.Prelude
import Clash.Explicit.Testbench

f :: Unsigned 8 -> Unsigned 8
f x = x * 3
{-# OPAQUE f #-}

g :: Unsigned 8 -> Bool
g x = x > 100
{-# OPAQUE g #-}

topEntity :: Unsigned 8 -> Unsigned 8 -> Unsigned 8 -> (Unsigned 8, Bool)
topEntity x y z = case g x of
  True -> (f y, g y)
  False -> (f z, g z)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput =
    stimuliGenerator clk rst
      ((0, 5, 1) :> (200, 5, 1) :> (200, 150, 120) :> (0, 150, 120) :> Nil)
  expectedOutput =
    outputVerifier' clk rst ((3, False) :> (15, False) :> (194, True) :> (104, True) :> Nil)
  done = expectedOutput (fmap (\(x, y, z) -> topEntity x y z) testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
