-- | The VHDL process for 'replace' wasn't sensitive to a value that is inlined
-- into a primitive with a template function, so it missed changes of that value.
module T3633ReplaceSensitivityList where

import Data.Monoid (Ap(getAp))
import Data.String.Interpolate (__i)

import Clash.Annotations.Primitive (HDL(VHDL), Primitive(InlineYamlPrimitive))
import Clash.Backend (expr)
import Clash.Explicit.Testbench
import Clash.Netlist.Types (BlackBoxContext(bbInputs), TemplateFunction(..))
import Clash.Prelude

-- | Renders as its argument
passThrough :: Signed 8 -> Signed 8
passThrough x = x
{-# OPAQUE passThrough #-}
{-# ANN passThrough (InlineYamlPrimitive [VHDL] [__i|
  BlackBox:
    name: T3633ReplaceSensitivityList.passThrough
    kind: Expression
    format: Haskell
    templateFunction: T3633ReplaceSensitivityList.passThroughTF
  |]) #-}

passThroughTF :: TemplateFunction
passThroughTF = TemplateFunction [0] (const True) $ \context ->
  getAp $ mconcat [expr False x | (x, _, _) <- bbInputs context]

topEntity :: Index 4 -> Signed 8 -> Vec 4 (Signed 8)
topEntity i x = replace i (passThrough x) (repeat 0)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  -- The index doesn't change, because the process is sensitive to it
  testInput = stimuliGenerator clk rst (1 :> 2 :> 3 :> Nil)
  expectedOutput = outputVerifier' clk rst
    $  (1 :> 0 :> 0 :> 0 :> Nil)
    :> (2 :> 0 :> 0 :> 0 :> Nil)
    :> (3 :> 0 :> 0 :> 0 :> Nil)
    :> Nil
  done = expectedOutput (topEntity 0 <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
