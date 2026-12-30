-- | The template of 'putChar' used @$ungetc@, which doesn't write to the file.
module PutChar where

import Clash.Explicit.Prelude hiding (putChar)
import Clash.Explicit.SimIO hiding (getLine)
import Clash.Explicit.Testbench

-- Write a character, and read it back
step :: File -> Unsigned 8 -> SimIO (Unsigned 8)
step file i = do
  _ <- rewind file
  putChar (if i > 3 then 'a' else 'b') file
  _ <- rewind file
  c <- getChar file
  pure (if c == 'a' then i else 0)

topEntity ::
  Clock System -> Signal System (Unsigned 8) -> Signal System (Unsigned 8)
topEntity clk = mealyIO clk step (openFile "./putChar.txt" "w+")
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (4 :> 2 :> 9 :> Nil)
  expectedOutput = outputVerifier' clk rst (4 :> 0 :> 9 :> Nil)
  done = expectedOutput (topEntity clk testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
