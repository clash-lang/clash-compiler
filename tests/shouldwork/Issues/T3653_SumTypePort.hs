-- | Clash didn't look through the synthesis attribute when it selected the
-- constructor and the fields of a sum type.
module T3653_SumTypePort where

import Clash.Annotations.SynthesisAttributes
import Clash.Explicit.Prelude
import Clash.Explicit.Testbench

data T = A | B (Unsigned 8) | C (Unsigned 8) | D
  deriving (Generic, NFDataX)

topEntity ::
  Signal System T `Annotate` 'BoolAttr "keep" 'True ->
  Signal System (Unsigned 8)
topEntity s = f <$> s
 where
  f (B x) = x
  f (C x) = x + 1
  f _     = 0
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (A :> B 3 :> C 254 :> D :> Nil)
  expectedOutput = outputVerifier' clk rst (0 :> 3 :> 255 :> 0 :> Nil)
  done = expectedOutput (topEntity testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
