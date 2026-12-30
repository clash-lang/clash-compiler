{-# LANGUAGE GADTs #-}

-- | Clash didn't solve type equalities such as @Unsigned 4 ~ Unsigned n@ for the
-- type variable bound by a GADT pattern. ANF then moved expressions that use
-- the variable out of its scope.
module SolvedTypeIndex where

import Clash.Explicit.Testbench
import Clash.Prelude

data Size a where
  SizeUnsigned :: SNat n -> Size (Unsigned n)
  SizeMaybe :: SNat n -> Size (Maybe (Unsigned n))
  SizeIndex :: SNat n -> Size (Index (n + 2))
  SizeFunction :: SNat n -> Size (Unsigned 8 -> Unsigned n)

sizeUnsigned :: Bool -> (Size (Unsigned 4), Bool)
sizeUnsigned b = (SizeUnsigned SNat, not b)
{-# OPAQUE sizeUnsigned #-}

sizeMaybe :: Bool -> (Size (Maybe (Unsigned 4)), Bool)
sizeMaybe b = (SizeMaybe SNat, not b)
{-# OPAQUE sizeMaybe #-}

sizeIndex :: Bool -> (Size (Index 6), Bool)
sizeIndex b = (SizeIndex SNat, not b)
{-# OPAQUE sizeIndex #-}

sizeFunction :: Bool -> (Size (Unsigned 8 -> Unsigned 4), Bool)
sizeFunction b = (SizeFunction SNat, not b)
{-# OPAQUE sizeFunction #-}

widen :: (Size a, Bool) -> a -> Unsigned 8
widen (size, b) x = go size b x
{-# INLINE widen #-}

go :: Size a -> Bool -> a -> Unsigned 8
go (SizeUnsigned SNat) b x = if b then resize x else 100
go (SizeMaybe SNat) b x = if b then maybe 50 resize x else 101
go (SizeIndex SNat) b x = if b then bitCoerce (resize x :: Index 256) else 102
go (SizeFunction SNat) b f = if b then resize (f 9) else 103
{-# OPAQUE go #-}

topEntity ::
  Bool -> Unsigned 4 -> Index 6 -> (Unsigned 8, Unsigned 8, Unsigned 8, Unsigned 8)
topEntity b x y =
  ( widen (sizeUnsigned b) x
  , widen (sizeMaybe b) (Just x)
  , widen (sizeIndex b) y
  , widen (sizeFunction b) (\a -> truncateB a + x) )
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst ((False, 11, 5) :> (True, 11, 5) :> Nil)
  expectedOutput =
    outputVerifier' clk rst ((11, 11, 5, 4) :> (100, 101, 102, 103) :> Nil)
  done = expectedOutput ((\(b, x, y) -> topEntity b x y) <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
