-- | 'unsafeCoerce' between different types of the same size reinterprets the
-- bits.
module UnsafeCoerceSameSize where

import Clash.Explicit.Prelude
import Clash.Explicit.Testbench
import Unsafe.Coerce (unsafeCoerce)

data Sample = Sample (Unsigned 4) Bool

topEntity ::
  Signal System (Unsigned 8) ->
  Signal System (Vec 2 (Unsigned 4)) ->
  Signal System Bool ->
  Signal System Sample ->
  Signal System (Signed 8, BitVector 8, Bit, (Unsigned 4, Bool))
topEntity a v b s =
  bundle (fmap unsafeCoerce a, fmap unsafeCoerce v, fmap unsafeCoerce b, fmap unsafeCoerce s)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst
    ( (200, 3 :> 10 :> Nil, True, Sample 9 False)
   :> (5, 15 :> 1 :> Nil, False, Sample 2 True)
   :> Nil )
  expectedOutput = outputVerifier' clk rst
    ((-56, 0x3a, 1, (9, False)) :> (5, 0xf1, 0, (2, True)) :> Nil)
  done = expectedOutput (topEntity `uncurry4` unbundle testInput)
  uncurry4 f (a, b, c, d) = f a b c d
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
