-- | The evaluator made the result of a primitive undefined when any of its
-- arguments was, also when the primitive doesn't use that argument.
module T3642_UnusedUndefinedArgument where

import Clash.Prelude
import Clash.Explicit.Testbench

-- The initial value is only used when no element is larger than 3
firstLarge :: Vec n (Unsigned 8) -> Unsigned 8
firstLarge = foldr step (error "impossible")
 where
  step x rest = if x > 3 then x else rest

topEntity :: Unsigned 8 -> Unsigned 8 -> Vec 5 (Unsigned 8)
topEntity a b =
     firstLarge (a :> 200 :> b :> Nil)
  :> foldr const (error "not empty") (b :> Nil)
  :> sum (takeI ((a :> b :> Nil) ++ (errorX "unused" :: Vec 2 (Unsigned 8))) :: Vec 2 (Unsigned 8))
  :> last (iterateI (const a) (errorX "unused") :: Vec 3 (Unsigned 8))
  :> sum (zipWith const (a :> b :> Nil) (errorX "unused"))
  :> Nil
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst ((1, 5) :> (9, 7) :> Nil)
  expectedOutput = outputVerifier' clk rst ((200 :> 5 :> 6 :> 1 :> 6 :> Nil) :> (9 :> 7 :> 16 :> 9 :> 16 :> Nil) :> Nil)
  done = expectedOutput (uncurry topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
