-- | Both uses of @step@ get a copy of its lambda, and one copy ends up inside
-- the other. Their arguments have the same variable names, but the condition of
-- the inner one shouldn't be decided with the argument of the outer one.
module T3636_EvaluatorShadowedLet where

import Clash.Prelude
import Clash.Explicit.Testbench

type U = Unsigned 8

topEntity :: U -> U -> Vec 3 (Vec 2 U) -> U
topEntity a b xs = step (3 :> a * b :> Nil) (foldr step 0 xs)
 where
  step :: Vec 2 U -> U -> U
  step v acc = if head v == 3 then acc + 1 else acc + last v
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst
    (  ((0 :> 7 :> Nil) :> (3 :> 9 :> Nil) :> (4 :> 20 :> Nil) :> Nil)
    :> ((3 :> 7 :> Nil) :> (3 :> 9 :> Nil) :> (3 :> 20 :> Nil) :> Nil)
    :> Nil )
  expectedOutput = outputVerifier' clk rst (29 :> 4 :> Nil)
  done = expectedOutput (topEntity 2 5 <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
