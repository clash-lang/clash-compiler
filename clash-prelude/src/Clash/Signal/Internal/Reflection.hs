{-|
  Copyright   : (C) 2026 QBayLogic B.V.
  License     : BSD2 (see the file LICENSE)
  Maintainer  : QBayLogic B.V. <devops@qbaylogic.com>

  Recover a physical clock's name from its runtime type.
-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE ExplicitNamespaces #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TemplateHaskell #-}

-- With -fexpose-all-unfoldings, GHC exposes the TypeRep pattern matches
-- even under OPAQUE. Loading them during synthesis brings a CastTy into
-- GHC2Core (e.g. in ClockConfiguration on GHC 9.12). Keep this exception
-- local to reflection so Clash can still reduce renderDomainName.
{-# OPTIONS_GHC -fno-expose-all-unfoldings #-}

module Clash.Signal.Internal.Reflection (typeRepDomainName) where

import Type.Reflection
  (TypeRep, SomeTypeRep(..),
#if __GLASGOW_HASKELL__ >= 914
   data App, data Con',
#else
   pattern App, pattern Con',
#endif
   tyConPackage, tyConModule, tyConName)
import Clash.Annotations.Primitive (dontTranslate)
import Clash.Signal.Internal.Name (DomainName(..))

-- | Recover the type and kind arguments used to identify a clock at runtime.
typeRepDomainName :: TypeRep a -> DomainName
typeRepDomainName (App f a) =
  DomainApp (typeRepDomainName f) (typeRepDomainName a)
typeRepDomainName (Con' tc kinds) =
  foldl DomainApp (DomainName name)
    [typeRepDomainName kind | SomeTypeRep kind <- kinds]
 where
  name
    -- TypeRep exposes type-level literals as synthetic TyCons, with their
    -- already escaped spelling as the name.
    | tyConPackage tc == "base"
    , tyConModule tc `elem` ["GHC.TypeLits", "GHC.Internal.TypeLits"] = tyConName tc
    | '\'':occ <- tyConName tc = '\'' : qualified occ
    | otherwise = qualified (tyConName tc)
  qualified occ = "$" ++ tyConPackage tc ++ "$" ++ tyConModule tc ++ "$" ++ occ
{-# OPAQUE typeRepDomainName #-}
{-# ANN typeRepDomainName dontTranslate #-}
