module T3573_integerToNatural where

import Clash.Explicit.Testbench
import Clash.Prelude
import GHC.Natural (Natural)
import GHC.Num.Integer (integerToNatural)

topEntity :: Integer -> Natural
topEntity = integerToNatural
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst ((-5) :> 0 :> 5 :> Nil)
  expectedOutput = outputVerifier' clk rst (5 :> 0 :> 5 :> Nil)
  done = expectedOutput (topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
