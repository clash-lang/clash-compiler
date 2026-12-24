-- | Functions that rearrange a vector of functions that is only known at run
-- time. Clash has to unroll them, because it cannot represent such a vector.
module RearrangeFunctions where

import Clash.Prelude
import Clash.Explicit.Testbench

type Function = Unsigned 8 -> Unsigned 8

-- | A vector of @n@ different functions
functions :: KnownNat n => Bool -> Unsigned 8 -> Vec n Function
functions b x = if b then map (*) ys else map (+) ys
 where
  ys = iterateI (+ 1) x

-- | Only the first element is known at compile time
partlyKnown :: Bool -> Unsigned 8 -> Vec 4 Function
partlyKnown b x = subtract x :> functions b x

apply :: Unsigned 8 -> Vec n Function -> Vec n (Unsigned 8)
apply y = map ($ y)

reversed, selected, rotatedLeft, rotatedRight, swapped ::
  Bool -> Unsigned 8 -> Unsigned 8 -> Vec 4 (Unsigned 8)
reversed b x y = apply y (reverse (functions b x))
selected b x y = apply y (select d1 d2 d4 (functions b x :: Vec 8 Function))
rotatedLeft b x y = apply y (rotateLeftS (partlyKnown b x) d1)
rotatedRight b x y = apply y (rotateRightS (partlyKnown b x) d5)
swapped b x y = apply y (r ++ l)
 where
  (l, r) = splitAt d1 (partlyKnown b x)

concatenated :: Bool -> Unsigned 8 -> Unsigned 8 -> Vec 4 (Unsigned 8)
concatenated b x y = apply y (concat (functions b x :> functions (not b) x :> Nil))

transposed :: Bool -> Unsigned 8 -> Unsigned 8 -> Vec 16 (Unsigned 8)
transposed b x y = concat (map (apply y) (transpose rows))
 where
  rows = map (functions b) (iterateI (+ 4) x) :: Vec 4 (Vec 4 Function)

topEntity :: Bool -> Unsigned 8 -> Unsigned 8 -> Vec 10 (Vec 4 (Unsigned 8))
topEntity b x y =
     reversed b x y
  :> selected b x y
  :> rotatedLeft b x y
  :> rotatedRight b x y
  :> swapped b x y
  :> concatenated b x y
  :> unconcatI (transposed b x y)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst ((True, 2, 10) :> (False, 2, 10) :> Nil)
  expectedOutput =
    outputVerifier' clk rst
      (  (  (50 :> 40 :> 30 :> 20 :> Nil)
         :> (30 :> 50 :> 70 :> 90 :> Nil)
         :> (20 :> 30 :> 40 :> 8 :> Nil)
         :> (40 :> 8 :> 20 :> 30 :> Nil)
         :> (20 :> 30 :> 40 :> 8 :> Nil)
         :> (20 :> 30 :> 12 :> 13 :> Nil)
         :> (20 :> 60 :> 100 :> 140 :> Nil)
         :> (30 :> 70 :> 110 :> 150 :> Nil)
         :> (40 :> 80 :> 120 :> 160 :> Nil)
         :> (50 :> 90 :> 130 :> 170 :> Nil)
         :> Nil )
      :> (  (15 :> 14 :> 13 :> 12 :> Nil)
         :> (13 :> 15 :> 17 :> 19 :> Nil)
         :> (12 :> 13 :> 14 :> 8 :> Nil)
         :> (14 :> 8 :> 12 :> 13 :> Nil)
         :> (12 :> 13 :> 14 :> 8 :> Nil)
         :> (12 :> 13 :> 20 :> 30 :> Nil)
         :> (12 :> 16 :> 20 :> 24 :> Nil)
         :> (13 :> 17 :> 21 :> 25 :> Nil)
         :> (14 :> 18 :> 22 :> 26 :> Nil)
         :> (15 :> 19 :> 23 :> 27 :> Nil)
         :> Nil )
      :> Nil )
  done = expectedOutput ((\(b, x, y) -> topEntity b x y) <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
