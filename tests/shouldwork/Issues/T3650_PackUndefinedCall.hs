-- | GHC knows that 'invalid' never returns, and moves its call into an empty
-- case-expression. Clash translated that to a value that isn't an XException,
-- so 'pack' didn't turn it into undefined bits and the whole result became
-- undefined.
module T3650_PackUndefinedCall where

import Clash.Explicit.Testbench
import Clash.Prelude

invalid :: Unsigned 8 -> Unsigned 8
invalid x = if x > 3 then errorX "too large" else errorX "too small"

topEntity :: Unsigned 8 -> BitVector 8
topEntity x = pack (invalid x) .|. pack x
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (255 :> 12 :> Nil)
  expectedOutput = outputVerifierBitVector' clk rst
    ($(bLit "11111111") :> $(bLit "....11..") :> Nil)
  done = expectedOutput (topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
