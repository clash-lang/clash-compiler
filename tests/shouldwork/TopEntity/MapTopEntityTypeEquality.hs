-- 'map' looks at the definition of the function it gets. For a top entity with
-- a type equality constraint, that definition still had its type variable,
-- while the type argument was already gone from the call.
module MapTopEntityTypeEquality where

import Clash.Explicit.Prelude
import Clash.Explicit.Testbench

increment :: (n ~ 8) => Unsigned n -> Unsigned n
increment x = x + 1
{-# OPAQUE increment #-}
{-# ANN increment (defSyn "increment") #-}

accumulate ::
  (dom ~ System) =>
  Clock dom -> Reset dom -> Signal dom (Unsigned 8) -> Signal dom (Unsigned 8)
accumulate clk rst x = y
 where
  y = register clk rst enableGen 0 (y + x)
{-# OPAQUE accumulate #-}
{-# ANN accumulate (defSyn "accumulate") #-}

topEntity ::
  Clock System ->
  Reset System ->
  Signal System (Vec 3 (Unsigned 8)) ->
  Signal System (Vec 3 (Unsigned 8))
topEntity clk rst xs =
  bundle (map (accumulate clk rst) (unbundle (map increment <$> ys)))
 where
  -- This call is evaluated when it still has its type argument
  ys = if increment 3 == 4 then xs else pure (repeat 0)
{-# OPAQUE topEntity #-}
{-# ANN topEntity (defSyn "topEntity") #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = pure (1 :> 2 :> 3 :> Nil)
  expectedOutput = outputVerifier' clk rst
    (  (0 :> 0 :> 0 :> Nil)
    :> (2 :> 3 :> 4 :> Nil)
    :> (4 :> 6 :> 8 :> Nil)
    :> (6 :> 9 :> 12 :> Nil)
    :> Nil)
  done = expectedOutput (topEntity clk rst testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
