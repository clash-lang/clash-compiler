{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE UndecidableInstances #-}

module PolykindedDataFamily where

import Clash.Prelude
import Clash.Explicit.Testbench
import Data.Kind (Type)

data family Tagged (label :: k) :: Type
data instance Tagged (label :: Bool)
newtype instance Tagged (label :: Nat) = NatTagged (Unsigned 8)

data family D (a :: Type)
data instance D (Maybe a) = DM a

data family P (a :: Type) (b :: Type)
data instance P a a = PSame a

type family Width (a :: Type) :: Nat
type instance Width (Tagged label) = 8
type instance Width (D a) = SameWidth a (Maybe Bool)
type instance Width (P a b) = SameWidth a b

type family SameWidth a b :: Nat where
  SameWidth a a = 8

type family WidthOf (f :: k -> Type) :: Nat
type instance WidthOf (Tagged @k) = 8

-- Keep the helper polymorphic until Clash specializes it. The Width equation
-- must still match the data-family argument after specialization (#3548).
bump
  :: forall a
   . KnownNat (Width a)
  => Unsigned (Width a)
  -> Unsigned (Width a)
bump x = x + 1
{-# OPAQUE bump #-}

-- The representation must also match before its label argument is supplied.
bumpHigher
  :: forall (f :: Bool -> Type)
   . KnownNat (WidthOf f)
  => Unsigned (WidthOf f)
  -> Unsigned (WidthOf f)
bumpHigher x = x + 1
{-# OPAQUE bumpHigher #-}

topEntity :: Unsigned 8 -> Vec 5 (Unsigned 8)
topEntity x =
     bump @(Tagged 'True) x
  :> bump @(Tagged 0) x
  :> bumpHigher @(Tagged @Bool) x
  :> bump @(D (Maybe Bool)) x
  :> bump @(P Bool Bool) x
  :> Nil

testBench :: Signal System Bool
testBench = done
 where
  input = stimuliGenerator clk rst (0 :> 1 :> 41 :> 255 :> Nil)
  expected = map repeat (1 :> 2 :> 42 :> 0 :> Nil)
  done = outputVerifier' clk rst expected (topEntity <$> input)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
