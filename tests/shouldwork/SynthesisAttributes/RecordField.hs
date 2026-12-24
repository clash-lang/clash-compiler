-- | The attributes made the type of the record in expressions different from the
-- type in its declaration. That gave invalid VHDL and SystemVerilog.
module RecordField where

import Clash.Annotations.SynthesisAttributes
import Clash.Explicit.Prelude
import Clash.Explicit.Testbench

type Keep = 'BoolAttr "keep" 'True

data R = R
  { values :: Vec 2 (Unsigned 8) `Annotate` Keep
  , valid :: Bool `Annotate` Keep
  }

f :: Unsigned 8 -> Bool -> R
f x b = R (x :> 7 :> Nil) (not b)
{-# OPAQUE f #-}

topEntity :: Unsigned 8 -> Bool -> (Unsigned 8, Bool)
topEntity x b = (fold (+) (values r), valid r)
 where
  r = f x b
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst ((1, True) :> (5, False) :> Nil)
  expectedOutput = outputVerifier' clk rst ((8, False) :> (12, True) :> Nil)
  done = expectedOutput (uncurry topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
