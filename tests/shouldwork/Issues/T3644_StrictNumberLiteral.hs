{-# LANGUAGE BangPatterns #-}

-- | The evaluator failed on a pattern match on the constructor of a number type
-- (which is how GHC makes an argument strict) when the subject was a literal.
module T3644_StrictNumberLiteral where

import Clash.Prelude
import Clash.Explicit.Testbench

onBit :: Bit -> Signed 8 -> Signed 8
onBit !b x = if x > 3 then x + unpack (resize (pack b)) else x

onBitVector :: BitVector 3 -> Signed 8 -> Signed 8
onBitVector !b x = if x > 3 then x + unpack (resize b) else x

onIndex :: Index 5 -> Signed 8 -> Signed 8
onIndex !i x = if x > 3 then x + unpack (resize (pack i)) else x

onSigned :: Signed 3 -> Signed 8 -> Signed 8
onSigned !s x = if x > 3 then x + resize s else x

onUnsigned :: Unsigned 3 -> Signed 8 -> Signed 8
onUnsigned !u x = if x > 3 then x + unpack (resize (pack u)) else x

topEntity :: Signed 8 -> Vec 5 Bool
topEntity x =
     (if onBit 1 x * 3 <= 20 then True else x > 7)
  :> (if onBitVector 2 x * 3 <= 20 then True else x > 7)
  :> (if onIndex 3 x * 3 <= 20 then True else x > 7)
  :> (if onSigned (-4) x * 3 <= 20 then True else x > 7)
  :> (if onUnsigned 5 x * 3 <= 20 then True else x > 7)
  :> Nil
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (4 :> 5 :> 7 :> 10 :> Nil)
  expectedOutput = outputVerifier' clk rst ((True :> True :> False :> True :> False :> Nil) :> (True :> False :> False :> True :> False :> Nil) :> (False :> False :> False :> True :> False :> Nil) :> (True :> True :> True :> True :> True :> Nil) :> Nil)
  done = expectedOutput (topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
