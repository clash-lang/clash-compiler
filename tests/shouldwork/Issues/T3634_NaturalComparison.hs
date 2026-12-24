{-# LANGUAGE MagicHash #-}

-- | The VHDL templates of these functions assigned a result of 'to_unsigned' to
-- an 'Int#', which is signed.
module T3634_NaturalComparison where

import Clash.Explicit.Testbench
import Clash.Prelude
import GHC.Exts (Int (I#))
import GHC.Num.Natural

topEntity :: Natural -> Natural -> (Int, Int, Int, Int, Int, Int)
topEntity a b =
  ( I# (naturalEq# a b)
  , I# (naturalNe# a b)
  , I# (naturalLe# a b)
  , I# (naturalLt# a b)
  , I# (naturalGe# a b)
  , I# (naturalGt# a b)
  )
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst ((3, 5) :> (5, 5) :> (7, 2) :> Nil)
  expectedOutput = outputVerifier' clk rst
    $  (0, 1, 1, 1, 0, 0)
    :> (1, 0, 1, 0, 1, 0)
    :> (0, 1, 0, 0, 1, 1)
    :> Nil
  done = expectedOutput (uncurry topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
