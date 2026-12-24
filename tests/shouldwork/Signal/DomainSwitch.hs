module DomainSwitch where

import Clash.Explicit.Prelude
import Clash.Explicit.Testbench

data Private
type instance ClockDomainOf Private = System
instance KnownDomain Private

type instance SupportsSwitchingTo System Private = 'True

-- Switching the four inputs must leave the register on the same clock
-- and preserve its one-cycle delay.
topEntity
  :: Clock System
  -> Reset System
  -> Enable System
  -> Signal System Bool
  -> Signal Private Bool
topEntity clk rst en x =
  register (switchClockDomain clk) (switchResetDomain rst)
    (switchEnableDomain en) False (switchDomain x)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
  input = stimuliGenerator clk rst (True :> False :> True :> Nil)
  expected = False :> True :> False :> True :> Nil
  done = outputVerifier clk (switchClockDomain clk) rst expected
    (topEntity clk rst enableGen input)
{-# OPAQUE testBench #-}
