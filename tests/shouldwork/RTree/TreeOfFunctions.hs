-- | Matching on 'LR' and 'BR' in a tree of functions. Clash cannot represent such
-- a tree, so it has to eliminate the primitives behind these patterns.
module TreeOfFunctions where

import Clash.Prelude
import Clash.Explicit.Testbench

functions :: Bool -> Unsigned 8 -> RTree 2 (Unsigned 8 -> Unsigned 8)
functions b x =
  if b
    then BR (BR (LR (+ x)) (LR (xor 3))) (BR (LR (* x)) (LR (subtract 5)))
    else trepeat (* 3)

topEntity :: Bool -> Unsigned 8 -> Unsigned 8 -> (Unsigned 8, Unsigned 8, Unsigned 8)
topEntity b x y = case (LR (+ 1), functions b x) of
  (LR f, BR (BR (LR g) _) (BR _ (LR h))) -> (f y, g y, h y)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst ((True, 2, 10) :> (False, 2, 10) :> Nil)
  expectedOutput = outputVerifier' clk rst ((11, 12, 5) :> (11, 30, 30) :> Nil)
  done = expectedOutput ((\(b, x, y) -> topEntity b x y) <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
