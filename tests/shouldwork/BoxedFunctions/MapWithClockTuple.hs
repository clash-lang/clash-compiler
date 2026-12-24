-- 'stage' only gets its clock and reset here, the last argument comes from
-- 'map'. When Clash split the tuple into two arguments, it dropped that last
-- argument from the type of 'stage'.
module MapWithClockTuple where

import Clash.Explicit.Prelude
import Clash.Explicit.Testbench

stage ::
  (Clock System, Reset System) ->
  Signal System (Unsigned 8) ->
  Signal System (Unsigned 8)
stage (clk, rst) x = register clk rst enableGen 5 x
{-# OPAQUE stage #-}

topEntity ::
  Clock System ->
  Reset System ->
  Signal System (Vec 3 (Unsigned 8)) ->
  Signal System (Vec 3 (Unsigned 8))
topEntity clk rst xs = bundle (map (stage (clk, rst)) (unbundle xs))
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst ((1 :> 2 :> 3 :> Nil) :> (4 :> 5 :> 6 :> Nil) :> Nil)
  expectedOutput = outputVerifier' clk rst
    (  (5 :> 5 :> 5 :> Nil)
    :> (1 :> 2 :> 3 :> Nil)
    :> (4 :> 5 :> 6 :> Nil)
    :> Nil)
  done = expectedOutput (topEntity clk rst testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
