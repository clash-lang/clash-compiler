-- | Only one constructor of the selected value has a register.
module SelectSum where

import Clash.Explicit.Prelude
import Clash.Explicit.SimIO

data Target = Register (Reg (Unsigned 8)) | Constant (Unsigned 8)

step ::
  (Reg (Unsigned 8), Reg (Unsigned 8)) -> Unsigned 8 -> SimIO (Unsigned 8)
step (a, b) i = do
  let target = if i > 4 then Register a else if i > 2 then Constant i else Register b
  old <- case target of
    Register r -> readReg r
    Constant x -> pure x
  case target of
    Register r -> writeReg r (old + i)
    Constant _ -> writeReg a old
  readReg b

topEntity ::
  Clock System -> Signal System (Unsigned 8) -> Signal System (Unsigned 8)
topEntity clk = mealyIO clk step (do { a <- reg 0; b <- reg 0; pure (a, b) })
