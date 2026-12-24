-- | The elements of @sums@ depend on each other, so there's no order in which
-- the function given to 'mealyIO' can assign its variables.
module CyclicVector where

import Clash.Explicit.Prelude
import Clash.Explicit.SimIO

step :: Reg (Unsigned 8) -> Unsigned 8 -> SimIO (Unsigned 8)
step r i = do
  old <- readReg r
  let sums :: Vec 3 (Unsigned 8)
      sums = (old + i) :> (sums !! 0 + i) :> (sums !! 1 + i) :> Nil
  writeReg r (sums !! 2)
  return (sums !! 1)

topEntity ::
  Clock System -> Signal System (Unsigned 8) -> Signal System (Unsigned 8)
topEntity clk = mealyIO clk step (reg 3)
