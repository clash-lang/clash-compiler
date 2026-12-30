-- | Clash unrolls a 'foldr' over a vector of tuples with a clock or reset. It
-- left the 'foldr' over the last element as is, which netlist generation could
-- not handle.
module FoldrClockReset where

import Clash.Explicit.Prelude
import Clash.Explicit.Testbench

stage ::
  Enable System ->
  (Clock System, Reset System) ->
  Signal System (Unsigned 8) ->
  Signal System (Unsigned 8)
stage en (clk, rst) x = register clk rst en 0 (x + 1)

topEntity ::
  Clock System ->
  Reset System ->
  Enable System ->
  Signal System (Unsigned 8) ->
  Signal System (Unsigned 8)
topEntity clk rst en i = foldr (stage en) i ((clk, rst) :> (clk, rst) :> Nil)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (1 :> 2 :> 3 :> 4 :> 5 :> Nil)
  expectedOutput = outputVerifier' clk rst (0 :> 1 :> 3 :> 4 :> 5 :> Nil)
  done = expectedOutput (topEntity clk rst enableGen testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
