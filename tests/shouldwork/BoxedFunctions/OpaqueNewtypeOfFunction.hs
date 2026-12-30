-- Clash splits clocks and resets off from product arguments. It didn't see the
-- arguments that a function gets through a newtype in its result.
module OpaqueNewtypeOfFunction where

import Clash.Explicit.Prelude
import Clash.Explicit.Testbench

type S = Signal System (Unsigned 8)

newtype Stage = Stage {runStage :: S -> S}
newtype ClockedStage = ClockedStage {runClockedStage :: (Clock System, Reset System, S) -> S}

stage :: (Clock System, Reset System) -> Stage
stage (clk, rst) = Stage (register clk rst enableGen 5)
{-# OPAQUE stage #-}

clockedStage :: ClockedStage
clockedStage = ClockedStage (\(clk, rst, x) -> register clk rst enableGen 9 (x + 1))
{-# OPAQUE clockedStage #-}

topEntity :: Clock System -> Reset System -> S -> S
topEntity clk rst x =
  runStage (stage (clk, rst)) (runClockedStage clockedStage (clk, rst, x)) + sum ys
 where
  -- The last argument of 'stage' comes from 'map'
  ys = map (runStage (stage (clk, rst))) (repeat @2 (pure 0))
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (10 :> 20 :> 30 :> 40 :> Nil)
  expectedOutput = outputVerifier' clk rst (15 :> 9 :> 11 :> 21 :> 31 :> Nil)
  done = expectedOutput (topEntity clk rst testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
