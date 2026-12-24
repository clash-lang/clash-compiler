-- The only value of a zero-width type used the constructor of a newtype in one
-- of its fields, but newtypes don't have a constructor in Clash's Core. Matching
-- on the fields of 'Node' then failed.
module ZeroWidthNewtypeField where

import Clash.Explicit.Testbench
import Clash.Prelude

data Node = Node (Index 1) (Index 1)
newtype Destination = Destination Node
data Route = Route Destination

topEntity :: Route -> Unsigned 8 -> Unsigned 8
topEntity (Route (Destination (Node x y))) a = if x == y then a else 0
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (1 :> 200 :> Nil)
  expectedOutput = outputVerifier' clk rst (1 :> 200 :> Nil)
  done = expectedOutput (topEntity (Route (Destination (Node 0 0))) <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
