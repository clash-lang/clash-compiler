-- | Flattening substituted a constant constructor application into the subject
-- of a case-expression, and left it there. Netlist generation then failed with
-- "Not in normal form".
module T3612 where

import Clash.Prelude
import Clash.Explicit.Testbench
import Data.Maybe (fromMaybe)

dup :: Bool -> a -> (a, a)
dup False _ = (undefined, undefined)
dup True x = (x, x)

swp :: Bool -> (a, b) -> (b, a)
swp False _ = (undefined, undefined)
swp True (a, b) = (b, a)

topEntity :: BitVector 8 -> BitVector 8 -> BitVector 8
topEntity x y = fromMaybe y (fst (dup True (Just (fst (swp True (x, 5))))))
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst ((1, 2) :> (3, 4) :> Nil)
  expectedOutput = outputVerifier' clk rst (5 :> 5 :> Nil)
  done = expectedOutput (uncurry topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
