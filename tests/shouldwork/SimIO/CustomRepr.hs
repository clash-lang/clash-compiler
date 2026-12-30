-- | A @case@ in a step function must compare with the bits of a custom bit
-- representation, not with the number of the constructor.
module CustomRepr where

import Clash.Annotations.BitRepresentation
import Clash.Explicit.Prelude
import Clash.Explicit.SimIO
import Clash.Explicit.Testbench

data Op = Increment | Decrement | Clear
  deriving (Generic, NFDataX)

{-# ANN module (DataReprAnn $(liftQ [t|Op|]) 2
  [ ConstrRepr 'Increment 0b11 0b10 []
  , ConstrRepr 'Decrement 0b11 0b01 []
  , ConstrRepr 'Clear     0b11 0b00 []
  ]) #-}

data Entry = Empty | Entry (Unsigned 7) | Last
  deriving (Generic, NFDataX)

{-# ANN module (DataReprAnn $(liftQ [t|Entry|]) 8
  [ ConstrRepr 'Empty 0b11111111 0b10000000 []
  , ConstrRepr 'Entry 0b10000000 0b00000000 [0b01111111]
  , ConstrRepr 'Last  0b11111111 0b10000001 []
  ]) #-}

step ::
  (Reg (Unsigned 7), Reg Entry) -> (Op, Entry) -> SimIO (Unsigned 7, Unsigned 7)
step (counter, value) (op, next) = do
  count <- readReg counter
  case op of
    Increment -> writeReg counter (count + 1)
    Decrement -> writeReg counter (count - 1)
    Clear -> writeReg counter 0
  old <- readReg value
  writeReg value next
  pure (count, case old of { Empty -> 0; Entry x -> x; Last -> 100 })

topEntity ::
  Clock System ->
  Signal System (Op, Entry) ->
  Signal System (Unsigned 7, Unsigned 7)
topEntity clk = mealyIO clk step start
 where
  start = do
    counter <- reg 0
    value <- reg (Entry 3)
    pure (counter, value)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput =
    stimuliGenerator clk rst
      (  (Clear, Entry 3)
      :> (Increment, Last)
      :> (Increment, Entry 5)
      :> (Decrement, Empty)
      :> (Increment, Entry 1)
      :> (Clear, Last)
      :> (Increment, Last)
      :> Nil )
  expectedOutput =
    outputVerifier' clk rst
      (  (0, 3)
      :> (0, 3)
      :> (1, 100)
      :> (2, 5)
      :> (1, 0)
      :> (2, 1)
      :> (0, 100)
      :> Nil )
  done = expectedOutput (topEntity clk testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
