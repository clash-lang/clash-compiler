{-# LANGUAGE TypeFamilies #-}
-- | Type families applied to a newtype must reduce with the instance of the
-- newtype, not with the instance of the type it wraps. See
-- https://github.com/clash-lang/clash-compiler/issues/760
module T760 where

import Clash.Explicit.Prelude
import Clash.Explicit.Testbench

newtype Age = Age (Unsigned 8)

class Narrow a where
  type Narrowed a
  narrow :: a -> Narrowed a

instance Narrow (Unsigned 8) where
  type Narrowed (Unsigned 8) = Bool
  narrow = (== 0)

instance Narrow Age where
  type Narrowed Age = Unsigned 4
  narrow (Age x) = truncateB x + 1

-- | The wrapped type, @Vec 2 Bit@, has no instance.
newtype Pair = Pair (Vec 2 Bit)

instance Narrow Pair where
  type Narrowed Pair = Bit
  narrow (Pair x) = head x

duplicate :: forall b. b -> (b, b)
duplicate x = (x, x)
{-# NOINLINE duplicate #-}

twice :: forall a. Narrow a => a -> (Narrowed a, Narrowed a)
twice x = duplicate (narrow x)
{-# NOINLINE twice #-}

topEntity :: (Unsigned 8, Vec 2 Bit) -> ((Unsigned 4, Unsigned 4), (Bit, Bit))
topEntity (x, y) = (twice (Age x), twice (Pair y))
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst
    ((0x00, 0 :> 1 :> Nil) :> (0x1f, 1 :> 0 :> Nil) :> (0xfd, 1 :> 1 :> Nil) :> Nil)
  expectedOutput = outputVerifier' clk rst
    (((0x1, 0x1), (0, 0)) :> ((0x0, 0x0), (1, 1)) :> ((0xe, 0xe), (1, 1)) :> Nil)
  done = expectedOutput (fmap topEntity testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
