-- | DEC replaced the @f x@ bound to @s@ by the lifted @f y@, in the copy of the
-- let-binding that it made for the argument of @g@.
module T3613 where

import Clash.Prelude
import Clash.Explicit.Testbench

f :: Unsigned 8 -> Unsigned 8
f x = x * 3
{-# OPAQUE f #-}

g :: Unsigned 8 -> Unsigned 8
g x = x + 1
{-# OPAQUE g #-}

topEntity :: Bool -> Unsigned 8 -> Unsigned 8 -> (Unsigned 8, Unsigned 8, Unsigned 8)
topEntity b x y = case b of
  True -> let s = f x in (g s, f y, s)
  False -> (g y, f x, 0)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst ((True, 2, 5) :> (False, 2, 5) :> Nil)
  expectedOutput = outputVerifier' clk rst ((7, 15, 6) :> (6, 6, 0) :> Nil)
  done = expectedOutput ((\(b, x, y) -> topEntity b x y) <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
