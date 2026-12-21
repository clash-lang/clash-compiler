{-# OPTIONS_GHC -O0 #-}
module AnnotatedSignal where

import Clash.Prelude
import Clash.Annotations.SynthesisAttributes

-- | A local signal with a synthesis attribute is used by more than one mapped
-- function.
topEntity ::
  Clock System ->
  Reset System ->
  Enable System ->
  Signal System (BitVector 8) ->
  ( Signal System (BitVector 8)
  , Signal System (BitVector 8)
  )
topEntity clk rst ena i = (leds, leds2)
 where
  leds = withClockResetEnable clk rst ena $ register 0 (liftA2 xor i next)

  leds2 = withClockResetEnable clk rst ena $ register 0 (liftA2 xor i next)

  next :: Signal System (BitVector 8) `Annotate` 'StringAttr "foo" "bar"
  next = withClockResetEnable clk rst ena $ register 0 leds
{-# OPAQUE topEntity #-}
