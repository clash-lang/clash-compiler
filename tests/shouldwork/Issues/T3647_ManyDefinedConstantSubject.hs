-- | X-optimization put the default alternative at the end, where 'caseCon'
-- didn't find it when the subject became constant afterwards.
module T3647_ManyDefinedConstantSubject where

import Clash.Explicit.Testbench
import Clash.Prelude

data Op = Add | Sub | Mul
  deriving (Generic, BitPack)

decode :: Bool -> Op
decode b = if b then Add else errorX "invalid instruction"

alu :: Op -> Unsigned 8 -> Unsigned 8 -> Unsigned 8
alu op x y = case op of
  Add -> x + y + 1
  Sub -> errorX "not supported"
  Mul -> x * y + 3

decodeInt :: Bool -> Int
decodeInt b = if b then 1 else errorX "invalid instruction"

aluInt :: Int -> Unsigned 8 -> Unsigned 8 -> Unsigned 8
aluInt op x y = case op of
  1 -> x + y + 1
  2 -> errorX "not supported"
  3 -> x * y + 3
  4 -> x * y
  _ -> errorX "invalid operation"

topEntity :: Bool -> Unsigned 8 -> Unsigned 8 -> (Unsigned 8, Unsigned 8)
topEntity b x y = (alu (decode b) x y, aluInt (decodeInt b) x y)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst ((1, 2) :> (30, 40) :> Nil)
  expectedOutput = outputVerifier' clk rst ((4, 4) :> (71, 71) :> Nil)
  done = expectedOutput (uncurry (topEntity True) <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
