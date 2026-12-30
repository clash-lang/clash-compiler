-- | ANF binds the fields of @Left@ and @Load@ outside of their alternatives. When
-- the evaluator got to such a binding with another constructor, it failed with a
-- @scrutinise@ error.
module T3643_CaseWithoutMatch where

import Clash.Prelude
import Clash.Explicit.Testbench

f :: Either (Unsigned 4) (Unsigned 8) -> Unsigned 8 -> Unsigned 8
f s x = case s of
  Left 1 -> x
  _      -> x * 13 - x * 5 + x * 6

data Op = Load (Unsigned 4, Bool) | Store (Unsigned 8)
  deriving (Generic, NFDataX, BitPack)

exec :: Op -> Unsigned 8 -> Unsigned 8
exec op acc = case op of
  Load (0, _)     -> acc
  Load (n, True)  -> acc + resize n * 3
  Load (n, False) -> acc - resize n * 5
  Store v         -> acc * v + 1

topEntity ::
  Unsigned 8 -> Unsigned 8 -> Op -> (Unsigned 8, Unsigned 8, Unsigned 8)
topEntity b x op = (f (Right b) x, exec (Store b) x, exec op x)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst
    $  (1, 5, Load (2, True))
    :> (9, 7, Load (1, False))
    :> (9, 7, Load (0, False))
    :> (2, 3, Store 10)
    :> Nil
  expectedOutput = outputVerifier' clk rst
    $  (70, 6, 11)
    :> (98, 64, 2)
    :> (98, 64, 7)
    :> (42, 7, 31)
    :> Nil
  done = expectedOutput ((\(b, x, op) -> topEntity b x op) <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
