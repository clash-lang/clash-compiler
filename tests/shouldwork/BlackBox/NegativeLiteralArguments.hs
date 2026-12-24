{-# LANGUAGE TemplateHaskellQuotes #-}

-- | Templates that put a minus sign in front of @~ARG@, @~CONST@ and @~ARGN@.
-- Rendering a negative literal there as @--8'sd77@ is a syntax error in
-- (System)Verilog.
module NegativeLiteralArguments where

import Clash.Annotations.Primitive (HDL (..), Primitive (InlineYamlPrimitive))
import Clash.Explicit.Testbench
import Clash.Prelude

negateArg :: Signed 8 -> Signed 8
negateArg !x = negate x
{-# OPAQUE negateArg #-}
{-# ANN negateArg (InlineYamlPrimitive [Verilog, SystemVerilog] $ unlines
  [ "BlackBox:"
  , "  name: " <> show 'negateArg
  , "  kind: Expression"
  , "  template: -~ARG[0]"
  ]) #-}

negateConst :: Signed 8 -> Signed 8
negateConst !x = negate x
{-# OPAQUE negateConst #-}
{-# ANN negateConst (InlineYamlPrimitive [Verilog, SystemVerilog] $ unlines
  [ "BlackBox:"
  , "  name: " <> show 'negateConst
  , "  kind: Expression"
  , "  template: -~CONST[0]"
  ]) #-}

-- | Applies a function to a literal. The function refers to it with @~ARGN@.
applyToLit :: (Signed 8 -> Signed 8) -> Signed 8 -> Signed 8
applyToLit f !x = f x
{-# OPAQUE applyToLit #-}
{-# ANN applyToLit (InlineYamlPrimitive [Verilog, SystemVerilog] $ unlines
  [ "BlackBox:"
  , "  name: " <> show 'applyToLit
  , "  kind: Declaration"
  , "  template: |-"
  , "    ~INST 0"
  , "      ~OUTPUT <= ~RESULT~ ~TYPO~"
  , "      ~INPUT <= ~LIT[1]~ ~TYP[1]~"
  , "    ~INST"
  ]) #-}

topEntity :: Signed 8 -> (Signed 8, Signed 8, Signed 8)
topEntity x =
  ( x + negateArg (-77)
  , x + negateConst (-78)
  , x + applyToLit (\y -> negate y - 1) (-79)
  )
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (0 :> 1 :> -2 :> Nil)
  expectedOutput =
    outputVerifier' clk rst ((77, 78, 78) :> (78, 79, 79) :> (75, 76, 76) :> Nil)
  done = expectedOutput (topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
