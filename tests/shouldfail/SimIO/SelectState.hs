-- | Selecting a product that contains a register copies the register too.
module SelectState where

import Clash.Explicit.Prelude
import Clash.Explicit.SimIO

data S = S { register0 :: Reg (Unsigned 8), register1 :: Reg (Unsigned 8), count :: Unsigned 8 }

step :: S -> Unsigned 8 -> SimIO (Unsigned 8)
step s i = do
  let t = if i > 4 then s else s { count = i }
  old <- readReg (register0 t)
  writeReg (register1 t) (old + count t)
  writeReg (register0 t) (old + i)
  readReg (register1 t)

topEntity ::
  Clock System -> Signal System (Unsigned 8) -> Signal System (Unsigned 8)
topEntity clk =
  mealyIO clk step (do { a <- reg 0; b <- reg 0; pure (S a b 1) })
