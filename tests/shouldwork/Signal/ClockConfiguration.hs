module ClockConfiguration where

import Clash.Explicit.Prelude
import Control.Monad (unless)
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.FilePath ((</>))

createClockDomain vSystem{vName="Fast", vPeriod=5000, vActiveEdge=Falling}

data Tagged a
type instance ClockDomainOf (Tagged a) = a
instance KnownClockDomain a => KnownDomain (Tagged a)

topEntity :: Clock (Tagged Fast) -> Signal (Tagged Fast) Bool -> Signal (Tagged Fast) Bool
topEntity clk x = delay clk enableGen False x
{-# ANN topEntity (defSyn "topEntity") #-}

mainVerilog :: IO ()
mainVerilog = do
  [root] <- getArgs
  let dir = root </> show 'topEntity
      check file fragment = do
        contents <- readFile file
        unless (fragment `isInfixOf` contents) $
          fail ("Missing " <> show fragment <> " in " <> file)
  check (dir </> "topEntity.v") "negedge clk"
  check (dir </> "topEntity.sdc") "-period 5.000 -waveform {0.000 2.500}"
