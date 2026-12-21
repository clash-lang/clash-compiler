module MappedDelay where

import Clash.Explicit.Prelude
import Clash.Explicit.Testbench

-- | A register keeps its initial value when a function is mapped over its
-- output. The register has no reset, so the first output depends on it.
topEntity ::
  Clock System ->
  Signal System Bool ->
  Signal System Bool
topEntity clk x = fmap not (delay clk enableGen True x)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (True :> False :> True :> True :> Nil)
  expectedOutput = outputVerifier' clk rst (False :> False :> True :> False :> Nil)
  done = expectedOutput (topEntity clk testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
