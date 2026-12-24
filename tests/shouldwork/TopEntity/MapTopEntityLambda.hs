-- Clash turned a lambda around a top entity into a partial application of that
-- top entity, which netlist generation can't handle as an argument of 'map'.
module MapTopEntityLambda where

import Clash.Explicit.Testbench
import Clash.Prelude

subTop :: Unsigned 8 -> Unsigned 8 -> Unsigned 8
subTop c x = c - x
{-# OPAQUE subTop #-}
{-# ANN subTop (defSyn "sub_top") #-}

topEntity :: Unsigned 8 -> Vec 3 (Unsigned 8) -> (Vec 3 (Unsigned 8), Vec 3 (Unsigned 8))
topEntity c xs = (map (\x -> subTop c x) xs, map (\x -> setName @"named" (subTop 9 x)) xs)
{-# OPAQUE topEntity #-}
{-# ANN topEntity (defSyn "topEntity") #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = pure (1 :> 2 :> 3 :> Nil)
  expectedOutput = outputVerifier' clk rst ((9 :> 8 :> 7 :> Nil, 8 :> 7 :> 6 :> Nil) :> Nil)
  done = expectedOutput (topEntity 10 <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
