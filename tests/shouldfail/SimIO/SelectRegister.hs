-- | Clash copied the value of the selected register, so writes to it were lost.
module SelectRegister where

import Clash.Explicit.Prelude
import Clash.Explicit.SimIO

step ::
  (Reg (Unsigned 8), Reg (Unsigned 8)) -> Unsigned 8 -> SimIO (Unsigned 8)
step (a, b) i = do
  let r = if i > 4 then a else b
  old <- readReg r
  writeReg r (old + i)
  pure old

topEntity ::
  Clock System -> Signal System (Unsigned 8) -> Signal System (Unsigned 8)
topEntity clk = mealyIO clk step ((,) <$> reg 0 <*> reg 0)
