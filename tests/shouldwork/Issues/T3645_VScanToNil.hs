-- | The evaluator evaluated the second argument of @zipWith@ also when the first
-- was @Nil@. 'scanl' relies on that not happening, so Clash didn't terminate.
module T3645_VScanToNil where

import Clash.Prelude
import Clash.Explicit.Testbench

topEntity :: Unsigned 8 -> Unsigned 8 -> Vec 4 (Unsigned 8)
topEntity x y = a + c :> last (smap (\_ e -> e * 3) sums) :> b ++ d
 where
  sums = scanl (+) 0 (x :> y :> Nil)
  a :> _ :> c :> Nil = sums
  b = dropI (reverse (scanl (+) x (y :> Nil))) :: Vec 1 (Unsigned 8)
  d = dropI (scanl1 (+) (x :> y :> x :> Nil)) :: Vec 1 (Unsigned 8)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst ((1, 5) :> (9, 7) :> Nil)
  expectedOutput = outputVerifier' clk rst ((6 :> 18 :> 1 :> 7 :> Nil) :> (16 :> 48 :> 9 :> 25 :> Nil) :> Nil)
  done = expectedOutput (uncurry topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
