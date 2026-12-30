-- | The lowest number of a 'Signed' was printed as @-8'sd128@ in
-- (System)Verilog. That is 128 instead of -128 in a wider expression.
module T3625_SignedMinBoundLiteral where

import Clash.Prelude
import Clash.Explicit.Testbench

topEntity :: Signed 8 -> (Signed 16, Signed 9)
topEntity x = (x `mul` (-128 :: Signed 8), x `add` (-128 :: Signed 8))
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (12 :> (-3) :> (-128) :> Nil)
  expectedOutput = outputVerifier' clk rst
    ((-1536, -116) :> (384, -131) :> (16384, -256) :> Nil)
  done = expectedOutput (topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
