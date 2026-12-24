-- | Functions that rearrange a vector, in ROM contents and in the initial value
-- of a register. They were translated to signals, while the HDL needs a
-- constant there.
module RearrangeConstant where

import Clash.Explicit.Prelude
import Clash.Explicit.Testbench

half :: Vec 4 (Unsigned 8)
half = 1 :> 5 :> 20 :> 90 :> Nil

topEntity ::
  Clock System ->
  Signal System (Unsigned 3) ->
  Signal System (Unsigned 8, Unsigned 8, Vec 18 (Unsigned 8))
topEntity clk addr = bundle (reversed, rotated, combine <$> state)
 where
  -- Two ROMs, because unrolling '++' evaluates all but its last argument
  reversed = rom clk enableGen (half ++ reverse half) addr
  rotated = rom clk enableGen (half ++ rotateRightS half d1) addr
  -- Without a reset, so that only the initial value sets the register
  state = register clk noReset enableGen
    ( reverse half
    , rotateRightS half d1
    , interleave d2 half
    , select d1 d2 d2 half
    , transpose (unconcatI half :: Vec 2 (Vec 2 (Unsigned 8))) )
    state
  combine (a, b, c, d, e) = a ++ b ++ c ++ d ++ concat e
  noReset = unsafeFromActiveHigh (pure False)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst $(listToVecTH [0 :: Unsigned 3 .. 7])
  expectedOutput = outputVerifier' clk rst
    $  (0, 0, fromRegister)
    :> (1, 1, fromRegister)
    :> (5, 5, fromRegister)
    :> (20, 20, fromRegister)
    :> (90, 90, fromRegister)
    :> (90, 90, fromRegister)
    :> (20, 1, fromRegister)
    :> (5, 5, fromRegister)
    :> (1, 20, fromRegister)
    :> Nil
  fromRegister =
       90 :> 20 :> 5 :> 1
    :> 90 :> 1 :> 5 :> 20
    :> 1 :> 20 :> 5 :> 90
    :> 5 :> 90
    :> 1 :> 20 :> 5 :> 90
    :> Nil
  done =
    expectedOutput
      (ignoreFor clk rst enableGen d1 (0, 0, fromRegister) (topEntity clk testInput))
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
