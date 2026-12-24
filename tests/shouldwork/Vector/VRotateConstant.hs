-- | Constant evaluation of 'rotateLeftS' can leave a concatenation with an
-- empty vector in its result.
module VRotateConstant where

import Clash.Prelude
import Clash.Explicit.Testbench

topEntity :: Index 3 -> Unsigned 8 -> (Vec 2 (Unsigned 8), Vec 2 (Unsigned 8), Unsigned 8)
topEntity i x =
  ( zipWith (+) (repeat x) (rotateLeftS (1 :> 2 :> Nil) d1)
  , rotateLeftS (init (1 :> 2 :> 3 :> Nil)) d1
  , rotateLeftS (1 :> 2 :> 3 :> Nil) d2 !! i )
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst ((0, 3) :> (1, 4) :> Nil)
  expectedOutput = outputVerifier' clk rst
    ((5 :> 4 :> Nil, 2 :> 1 :> Nil, 3) :> (6 :> 5 :> Nil, 2 :> 1 :> Nil, 1) :> Nil)
  done = expectedOutput (uncurry topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
