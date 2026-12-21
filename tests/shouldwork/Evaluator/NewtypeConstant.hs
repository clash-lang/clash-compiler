-- | Constants that are built from newtypes are still evaluated at compile
-- time: the index into the vector must be a literal in the HDL.
module NewtypeConstant where

import Clash.Explicit.Prelude
import Clash.Explicit.Testbench
import Data.Coerce (coerce)

newtype Offset = Offset (Index 4)
  deriving newtype (Eq, Num)

offsets :: Vec 3 Offset
offsets = map Offset (1 :> 1 :> 1 :> Nil)

topEntity :: Vec 4 (Unsigned 8) -> Unsigned 8
topEntity xs = xs !! (coerce (sum offsets) :: Index 4)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst ((1 :> 2 :> 3 :> 4 :> Nil) :> (5 :> 6 :> 7 :> 8 :> Nil) :> Nil)
  expectedOutput = outputVerifier' clk rst (4 :> 8 :> Nil)
  done = expectedOutput (fmap topEntity testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
