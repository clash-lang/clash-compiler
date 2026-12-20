module ApplicativeChain where

import Clash.Prelude
import Clash.Explicit.Testbench

-- Each `<*>` unrolls a `zipWith` over a vector of functions. Compiling this
-- used to take about 7^7 unrolling steps, because every step copied and then
-- unrolled the inner vectors of functions anew.
topEntity ::
  Vec 7 (Unsigned 8) -> Vec 7 (Unsigned 8) -> Vec 7 (Unsigned 8) ->
  Vec 7 (Unsigned 8) -> Vec 7 (Unsigned 8) -> Vec 7 (Unsigned 8) ->
  Vec 7 (Unsigned 8) -> Vec 7 (Unsigned 8)
topEntity as bs cs ds es fs gs = f <$> as <*> bs <*> cs <*> ds <*> es <*> fs <*> gs
 where
  f a b c d e g h = a + 2*b + 3*c + 4*d + 5*e + 6*g + 7*h
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  input k = iterateI (+1) (10*k)
  output =
    topEntity (input 0) (input 1) (input 2) (input 3) (input 4) (input 5) (input 6)
  expected = 96 :> 124 :> 152 :> 180 :> 208 :> 236 :> 8 :> Nil
  done = outputVerifier' clk rst (expected :> Nil) (pure output)
  clk  = tbSystemClockGen (not <$> done)
  rst  = systemResetGen
