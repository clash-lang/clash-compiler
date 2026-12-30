-- | The evaluator also split the vector after the last element that 'select'
-- takes. With too few elements left, that made the rest of the result undefined.
module T3646_VSelectLast where

import Clash.Prelude
import Clash.Explicit.Testbench

topEntity :: Unsigned 8 -> Unsigned 8 -> Unsigned 8 -> Vec 3 (Unsigned 8)
topEntity x y z = a :> b :> last (smap (\_ e -> e * 3) c) :> Nil
 where
  c = selectI d1 d3 (x :> y :> z :> 4 :> 5 :> Nil) :: Vec 2 (Unsigned 8)
  a :> b :> Nil = select d0 d2 d2 (x :> y :> z :> Nil)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst ((1, 5, 8) :> (9, 7, 3) :> Nil)
  expectedOutput = outputVerifier' clk rst ((1 :> 8 :> 15 :> Nil) :> (9 :> 3 :> 15 :> Nil) :> Nil)
  done = expectedOutput ((\(x, y, z) -> topEntity x y z) <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
