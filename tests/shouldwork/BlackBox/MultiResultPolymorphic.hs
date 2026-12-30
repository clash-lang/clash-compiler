{-# LANGUAGE OverloadedStrings #-}

-- | The types of the results depend on type variables of the primitive. Clash
-- failed to translate them, as it didn't look at the types of the call.
module MultiResultPolymorphic where

import Clash.Explicit.Testbench
import Clash.Netlist.BlackBox.Types
import Clash.Netlist.Types
import Clash.Prelude
import Clash.Primitives.DSL

swap :: BitVector n -> a -> (a, BitVector n)
swap x y = (y, x)
{-# OPAQUE swap #-}
{-# ANN swap (blackBoxHaskell 'swap 'swapBBF def{bo_multiResult=True}) #-}

swapBBF :: BlackBoxFunction
swapBBF _ _ _ _ =
  pure (Right (emptyBlackBoxMeta{bbKind=TDecl}, BBFunction "swap" 0 swapTF))

swapTF :: TemplateFunction
swapTF = TemplateFunction [] (const True) $ \bbCtx -> do
  let [(x, _), (y, _)] = tInputs bbCtx
  declarationReturn bbCtx "swap" (pure [y, x])

topEntity :: BitVector 8 -> Maybe (Unsigned 4) -> (Maybe (Unsigned 4), BitVector 8)
topEntity x y = swap x y
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst ((5, Just 6) :> (7, Nothing) :> Nil)
  expectedOutput = outputVerifier' clk rst ((Just 6, 5) :> (Nothing, 7) :> Nil)
  done = expectedOutput (uncurry topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
