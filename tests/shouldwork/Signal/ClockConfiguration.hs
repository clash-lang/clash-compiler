module ClockConfiguration where

import Clash.Explicit.Prelude
import Clash.Annotations.Primitive (Primitive(..), HDL(Verilog))
import Clash.Signal.Internal (ClockN)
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

-- A ClockN port must still be an HDL wire after the change to its Haskell representation.
negativePin :: ClockN Fast -> Bool
negativePin _ = False
{-# OPAQUE negativePin #-}
{-# ANN negativePin (InlineYamlPrimitive [Verilog]
  "BlackBox:\n  name: ClockConfiguration.negativePin\n  kind: Expression\n  template: ~ARG[0]") #-}

clockPort :: ClockN Fast -> Bool
clockPort = negativePin
{-# ANN clockPort (Synthesize "clockPort" [PortName "clkN"] (PortName "result")) #-}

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
  check (root </> show 'clockPort </> "clockPort.v") "assign result = clkN;"
