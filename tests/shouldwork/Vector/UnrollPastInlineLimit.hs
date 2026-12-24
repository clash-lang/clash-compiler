-- | Clash unrolls these, and inlines a function with a non-representable result
-- (@fmap@ of 'Maybe', and @fs@) for every element. These inlinings counted
-- towards the inline limit, although neither function is recursive.
module UnrollPastInlineLimit where

import Clash.Prelude
import Clash.Explicit.Testbench

topEntity ::
  (Vec 24 (Maybe (Unsigned 8)), Index 5, Unsigned 8) ->
  (Maybe (Vec 24 (Unsigned 8)), Vec 5 (Unsigned 8))
topEntity (xs, i, x) = (sequenceA xs, map ($ x) (rotateLeft fs i))
 where
  fs = map (\n y -> n + y) (iterateI (+ 10) x)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput =
    stimuliGenerator clk rst
      (  (map Just (iterateI (+ 1) 0), 0, 1)
      :> (Nothing :> map Just (iterateI (+ 1) 0), 2, 2)
      :> Nil )
  expectedOutput =
    outputVerifier' clk rst
      (  (Just (iterateI (+ 1) 0), 2 :> 12 :> 22 :> 32 :> 42 :> Nil)
      :> (Nothing, 24 :> 34 :> 44 :> 4 :> 14 :> Nil)
      :> Nil )
  done = expectedOutput (topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
