{-# OPTIONS_GHC -fno-specialise -fno-worker-wrapper #-}
-- | A signal of functions is returned by a function that is used in more
-- places than the inline limit allows.
module SignalOfFunctions where

import Clash.Explicit.Prelude
import Clash.Explicit.Testbench

step :: Signal System Bool -> Signal System (Unsigned 8 -> Unsigned 8)
step = fmap (\up -> if up then (+ 1) else subtract 1)
{-# INLINABLE step #-}

topEntity ::
  Signal System Bool ->
  Vec 24 (Signal System (Unsigned 8)) ->
  Vec 24 (Signal System (Unsigned 8))
topEntity up = map (step up <*>)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst ((True, 3) :> (False, 3) :> Nil)
  expectedOutput = outputVerifier' clk rst (repeat 4 :> repeat 2 :> Nil)
  (ups, xs) = unbundle testInput
  done = expectedOutput (bundle (topEntity ups (repeat xs)))
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
