{-# LANGUAGE AllowAmbiguousTypes #-}
{-# OPTIONS_GHC -O #-}

module T3587.Named where

import Clash.Prelude
import Data.Typeable (Proxy (..), Typeable, typeRep, typeRepFingerprint)

-- | With optimization, GHC inlines 'show' of the 'TypeRep' into a case on the
-- 'TypeRep' GADT, whose alternatives bind existential type variables.
class (Num a, Typeable a) => Named a where
  nameOf :: String
  nameOf = name @a

name :: forall a. Typeable a => String
name = show (typeRepFingerprint r) <> ":" <> show r
 where
  r = typeRep (Proxy @a)

instance KnownNat n => Named (Signed n)

-- | A 'String'-valued global instead of an application. Clash treats small
-- globals differently, so this needs to be a large one.
unsignedName :: String
unsignedName = show (typeRepFingerprint r) <> ":" <> show r
 where
  r = typeRep (Proxy @(Unsigned 8))

instance KnownNat n => Named (Unsigned n) where
  nameOf = unsignedName
