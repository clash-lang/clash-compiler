-- | Clash couldn't pass the constructors of 'RTree' to a higher-order primitive.
module Constructors where

import Clash.Prelude
import Clash.Explicit.Testbench

topEntity ::
  Vec 2 (Unsigned 8) ->
  Vec 2 (RTree 1 (Unsigned 8)) ->
  (Vec 2 (RTree 0 (Unsigned 8)), Vec 2 (RTree 2 (Unsigned 8)))
topEntity xs ts = (map LR xs, zipWith BR ts (reverse ts))
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  t = BR (LR 1) (LR 2)
  u = BR (LR 3) (LR 4)
  testInput = stimuliGenerator clk rst ((5 :> 6 :> Nil, t :> u :> Nil) :> Nil)
  expectedOutput = outputVerifier' clk rst
    ((LR 5 :> LR 6 :> Nil, BR t u :> BR u t :> Nil) :> Nil)
  done = expectedOutput (uncurry topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
