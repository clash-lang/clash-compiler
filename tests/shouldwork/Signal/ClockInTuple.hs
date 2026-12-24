-- The VHDL of 'stage' clocked its register with a copy of its clock. That copy
-- is a delta cycle late in simulation, so the register saw the new value of the
-- register in 'topEntity' instead of the old one.
module ClockInTuple where

import qualified Prelude as P

import Clash.Explicit.Prelude
import Clash.Explicit.Testbench

import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.FilePath ((</>))

stage ::
  ((Clock System, Reset System), Signal System Bool) ->
  Signal System (Unsigned 8) ->
  Signal System (Unsigned 8)
stage ((clk, rst), valid) x = regEn clk rst enableGen 7 valid x
{-# OPAQUE stage #-}

topEntity ::
  Clock System ->
  Reset System ->
  Signal System (Unsigned 8) ->
  Signal System Bool ->
  Signal System (Unsigned 8)
topEntity clk rst x valid = stage ((clk, rst), valid) (register clk rst enableGen 3 x)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (10 :> 11 :> 12 :> 13 :> Nil)
  expectedOutput = outputVerifier' clk rst (7 :> 3 :> 10 :> 11 :> 12 :> Nil)
  done = expectedOutput (topEntity clk rst testInput (pure True))
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}

-- | The arguments of 'stage' should have the names from its pattern
mainVerilog :: IO ()
mainVerilog = do
  [topDir] <- getArgs
  hdl <- readFile (topDir </> show 'topEntity </> "stage.v")
  P.mapM_ (assertIn hdl)
    [ "input wire  clk // clock"
    , "input wire  rst // reset"
    , "input wire  valid"
    ]
 where
  assertIn hdl needle
    | needle `isInfixOf` hdl = pure ()
    | otherwise = P.error ("Expected:\n\n  " <> needle <> "\n\nIn:\n\n" <> hdl)
