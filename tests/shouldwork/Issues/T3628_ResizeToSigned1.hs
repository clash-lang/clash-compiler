-- | The Verilog for resizing to @Signed 1@ selected zero bits, which simulators
-- and synthesis tools reject.
module T3628_ResizeToSigned1 where

import Clash.Prelude
import Clash.Explicit.Testbench

topEntity :: Signed 8 -> (Signed 1, Signed 2)
topEntity x = (resize x, resize x)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (1 :> (-2) :> 127 :> (-128) :> Nil)
  expectedOutput = outputVerifier' clk rst
    ((0, 1) :> (-1, -2) :> (0, 1) :> (-1, -2) :> Nil)
  done = expectedOutput (topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
