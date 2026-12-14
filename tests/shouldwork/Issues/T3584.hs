{-# LANGUAGE TypeFamilies #-}

-- | Issue #3584: Clash ran out of stack when it translated a data type that is
-- recursive through another type to hardware. Each of the recursive types of
-- the globals below made Clash run out of stack. @P@ and @Reg@ only mention
-- themselves as a phantom, so they can be translated.
module T3584 where

import Clash.Prelude
import Data.Proxy (Proxy (..))

-- Recursive through another data type
data A = A Int B
data B = BNil | BCons A

-- Recursive through the argument of another data type
data C = C Int (Maybe D)
data D = D C

-- A field with a recursive newtype
newtype S = S [S]
data R = R Int S

a :: A
a = A 3 BNil
{-# OPAQUE a #-}

c :: C
c = C 4 Nothing
{-# OPAQUE c #-}

r :: R
r = R 5 (S [])
{-# OPAQUE r #-}

-- Recursive through a type family
type family F a
type instance F Int = T
data G a = G (F a)
data T = T Int (G Int)

t :: T
t = T 6 (G (T 7 undefined))
{-# OPAQUE t #-}

-- Not recursive: the type only occurs as a phantom argument
data P = P (Unsigned 8) (Proxy P)
newtype Tagged s b = Tagged b
data Reg = Reg (Unsigned 8) (Tagged Reg (Unsigned 4))

topEntity :: Int -> P -> Reg -> (Int, P, Reg)
topEntity x (P u p) (Reg v (Tagged w)) =
  case a of
    A i _ -> case c of
      C j _ -> case r of
        R k _ -> case t of
          T l _ -> (i + j + k + l + x, P (u + 1) p, Reg (v + 1) (Tagged (w + 1)))
