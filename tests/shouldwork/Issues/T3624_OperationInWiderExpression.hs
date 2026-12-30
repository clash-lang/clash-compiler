-- | (System)Verilog computes an operation at the width of the expression it is
-- used in. An addition that is inlined into the template of a wider operation
-- kept its carry bit.
module T3624_OperationInWiderExpression where

import Clash.Prelude
import Clash.Explicit.Testbench
import Data.Int (Int8)
import Data.Word (Word8)

topEntity ::
  (Unsigned 8, Unsigned 8) ->
  (Signed 8, Signed 8) ->
  ( Unsigned 9, Unsigned 16, Unsigned 16, Signed 9, Signed 16, Unsigned 73
  , BitVector 9, Signed 16, Word8 )
topEntity (a, b) (c, d) =
  ( add (a + b) b
  , mul (a - b) a
  , fromIntegral (bitCoerce a + bitCoerce b :: Word8)
  , sub (c + d) d
  , mul (c * d) d
  , add (shiftL (complement 0) (fromEnum a) :: Unsigned 72) b
  , add (pack a + pack b) (pack b)
  , fromIntegral (bitCoerce c + bitCoerce d :: Int8)
  , (bitCoerce a + bitCoerce b :: Word8) `shiftR` 1
  )
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst
    $  ((255, 255), (127, 127))
    :> ((3, 5), (-128, -128))
    :> ((200, 100), (-100, 3))
    :> Nil
  expectedOutput = outputVerifier' clk rst
    $  (509, 0, 254, -129, 127, 255, 509, -2, 127)
    :> (13, 762, 8, 128, 0, 4722366482869645213693, 13, 0, 4)
    :> (144, 20000, 44, -100, -132, 100, 144, -97, 22)
    :> Nil
  done = expectedOutput (uncurry topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
