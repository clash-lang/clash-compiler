-- | The initial value of a register is a constant of a newtype, passed to a
-- function that is not inlined. The function must be specialized on it.
module NewtypeRegisterInit where

import Clash.Prelude

newtype Level = Level (Unsigned 8)
  deriving (Generic, NFDataX)

levelRegister ::
  HiddenClockResetEnable dom => Level -> Signal dom Level -> Signal dom Level
levelRegister initial = register initial
{-# OPAQUE levelRegister #-}

topEntity ::
  Clock System -> Reset System -> Enable System ->
  Signal System Level -> Signal System Level
topEntity clk rst en x =
  withClockResetEnable clk rst en (levelRegister (Level 3) x)
{-# OPAQUE topEntity #-}
