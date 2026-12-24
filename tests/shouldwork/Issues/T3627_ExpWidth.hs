-- | The template of 'Clash.Class.Exp.(^)' put the power in a @$signed@ or
-- @$unsigned@, so (System)Verilog computed it at the width of the base. The base
-- itself has to keep its own width: @a + 3@ and @b - 1@ wrap around.
module T3627_ExpWidth where

import Clash.Class.Exp ((^))
import Clash.Prelude hiding ((^))
import Clash.Explicit.Testbench

topEntity ::
  Unsigned 8 ->
  Signed 8 ->
  Index 10 ->
  (Unsigned 16, Signed 24, Index 100, Unsigned 16, Signed 24)
topEntity a b c = (a ^ d2, b ^ d3, c ^ d2, (a + 3) ^ d2, (b - 1) ^ d3)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst
    ((255, -128, 9) :> (12, -3, 3) :> (100, 127, 5) :> Nil)
  expectedOutput = outputVerifier' clk rst
    $  (65025, -2097152, 81, 4, 2048383)
    :> (144, -27, 9, 225, -64)
    :> (10000, 2048383, 25, 10609, 2000376)
    :> Nil
  done = expectedOutput ((\(a, b, c) -> topEntity a b c) <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
