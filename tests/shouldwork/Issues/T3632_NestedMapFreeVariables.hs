-- | The function given to the inner 'map' uses arguments of the function given
-- to 'zipWith'. Checking the template arguments of the inner function failed on
-- those.
module T3632_NestedMapFreeVariables where

import Clash.Prelude
import Clash.Explicit.Testbench

topEntity ::
  Vec 3 (Unsigned 8) ->
  Vec 2 (Unsigned 8) ->
  Vec 2 (Unsigned 8) ->
  Vec 2 (Vec 3 (Unsigned 8))
topEntity xs as bs = zipWith (\a b -> map (\x -> x * a + b) xs) as bs
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst
    $  (1 :> 2 :> 3 :> Nil, 10 :> 20 :> Nil, 5 :> 7 :> Nil)
    :> (4 :> 5 :> 6 :> Nil, 1 :> 2 :> Nil, 0 :> 100 :> Nil)
    :> Nil
  expectedOutput = outputVerifier' clk rst
    $  ((15 :> 25 :> 35 :> Nil) :> (27 :> 47 :> 67 :> Nil) :> Nil)
    :> ((4 :> 5 :> 6 :> Nil) :> (108 :> 110 :> 112 :> Nil) :> Nil)
    :> Nil
  done = expectedOutput ((\(xs, as, bs) -> topEntity xs as bs) <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
