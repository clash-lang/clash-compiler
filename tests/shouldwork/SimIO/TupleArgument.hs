-- | Two ways to get an assignment of a variable to another one in a procedural
-- block, which has to be a blocking assignment: an action with more than one local
-- binding on the right of @<-@, and a lazy match on a tuple with two equal fields.
module TupleArgument where

import Clash.Explicit.Prelude
import Clash.Explicit.SimIO
import Clash.Explicit.Testbench

type Pair = (Unsigned 8, Unsigned 8)

update :: Reg (Unsigned 8) -> Pair -> SimIO (Unsigned 8)
update r (a, b) = do
  old <- readReg r
  writeReg r (a `xor` b)
  return (a + b + old)

updateLazy :: Reg (Unsigned 8) -> Pair -> SimIO (Unsigned 8)
updateLazy r ab = do
  old <- readReg r
  let (a, b) = ab
  writeReg r (a + b)
  return (a * b + old)

step :: Reg (Unsigned 8) -> Pair -> SimIO (Unsigned 8)
step r i@(x, y) = do
  s <- update r i
  t <- updateLazy r (x + y, x + y)
  return (s + t)

topEntity :: Clock System -> Signal System Pair -> Signal System (Unsigned 8)
topEntity clk = mealyIO clk step (reg 6)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst ((1, 2) :> (7, 2) :> (9, 1) :> Nil)
  expectedOutput = outputVerifier' clk rst (21 :> 101 :> 136 :> Nil)
  done = expectedOutput (topEntity clk testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
