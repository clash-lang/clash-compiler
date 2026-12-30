-- The logic of the reset synchronizer was copied to every register that used the
-- synchronized reset. Copies can release their resets in different cycles.
module ClocksResetSynchronizer where

import qualified Prelude as P

import Clash.Clocks
import Clash.Prelude

import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.FilePath ((</>))

topEntity ::
  Clock System ->
  Clock System ->
  Signal System Bool ->
  Signal System Bit ->
  Signal System Bit
topEntity clkIn pllClk pllLocked =
  exposeClockResetEnable (register 1 . register 0) clk rst enableGen
 where
  (clk, rst) = clocksResetSynchronizer (pllClk, pllLocked) clkIn
{-# OPAQUE topEntity #-}

mainVerilog :: IO ()
mainVerilog = do
  [topDir] <- getArgs
  hdl <- readFile (topDir </> show 'topEntity </> "topEntity.v")
  -- Two in the reset synchronizer and two in 'topEntity'
  let nRegisters = P.length (P.filter ("always @(posedge" `isInfixOf`) (P.lines hdl))
  if nRegisters == 4
    then pure ()
    else P.error ("Expected 4 registers, got " <> show nRegisters <> ":\n\n" <> hdl)
