-- | The argument of 'negate' is a negative literal. Rendering that as
-- @--8'sd77@ is a syntax error in (System)Verilog.
module T3626_NegateNegativeLiteral where

import Clash.Prelude
import Clash.Explicit.Testbench
import GHC.Magic (noinline)

f :: Signed 8 -> (Signed 8, Signed 8)
f x = (x, -77)

topEntity :: Signed 8 -> (Signed 8, Signed 8)
topEntity x = (a, negate b)
 where
  -- 'noinline' stops GHC from exposing the literal, in which case Clash would
  -- evaluate 'negate'
  (a, b) = noinline f x
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (1 :> 2 :> 3 :> Nil)
  expectedOutput =
    outputVerifier' clk rst ((1, 77) :> (2, 77) :> (3, 77) :> Nil)
  done = expectedOutput (topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
