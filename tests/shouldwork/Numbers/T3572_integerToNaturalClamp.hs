module T3572_integerToNaturalClamp where

import Clash.Explicit.Testbench
import Clash.Prelude
import GHC.Natural (Natural)
import GHC.Num.Integer (integerToNaturalClamp)

topEntity :: Integer -> Natural
topEntity = integerToNaturalClamp
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst
    ((-9223372036854775808) :> (-5) :> (-1) :> 0 :> 1 :> 5 :> 9223372036854775807 :> Nil)
  expectedOutput = outputVerifier' clk rst
    (0 :> 0 :> 0 :> 0 :> 1 :> 5 :> 9223372036854775807 :> Nil)
  done = expectedOutput (topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
