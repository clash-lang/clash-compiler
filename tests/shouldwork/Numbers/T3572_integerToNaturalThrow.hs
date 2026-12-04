module T3572_integerToNaturalThrow where

import Clash.Explicit.Testbench
import Clash.Prelude
import GHC.Natural (Natural)
import GHC.Num.Integer (integerToNaturalThrow)

topEntity :: Integer -> Natural
topEntity = integerToNaturalThrow
{-# OPAQUE topEntity #-}

-- | A negative number gives an undefined result. The Verilog testbench compares
-- with @!==@, so an all-X result only matches an all-X expected value.
testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst ((-5) :> 0 :> 5 :> Nil)
  expectedOutput = outputVerifier' clk rst (errorX "negative" :> 0 :> 5 :> Nil)
  done = expectedOutput (topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
