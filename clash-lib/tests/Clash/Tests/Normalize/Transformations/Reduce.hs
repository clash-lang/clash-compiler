{-|
  Copyright   :  (C) 2026, QBayLogic B.V.
  License     :  BSD2 (see the file LICENSE)
  Maintainer  :  QBayLogic B.V. <devops@qbaylogic.com>

  Tests for "Clash.Normalize.Transformations.Reduce"
-}

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Clash.Tests.Normalize.Transformations.Reduce (tests) where

import Data.Default (def)

import Test.Tasty
import Test.Tasty.HUnit

import Clash.Core.HasType (inferCoreTypeOf)
import Clash.Core.Name (NameSort (User), mkUnsafeName)
import Clash.Core.Pretty (showPpr)
import Clash.Core.Term
  (IsMultiPrim (..), PrimInfo (..), PrimUnfolding (..), Term (..), WorkInfo (..), mkApps)
import Clash.Core.TyCon (AlgTyConRhs (..), TyCon (..), TyConMap)
import Clash.Core.Type (LitTy (..), Type (..), mkFunTy, mkTyConApp)
import Clash.Core.TysPrim (liftedTypeKind, typeNatKind)
import qualified Clash.Data.UniqMap as UniqMap
import Clash.Driver.Types (ClashEnv (..))
import Clash.Normalize.Transformations.Reduce (reducePrim)
import Clash.Normalize.Types (NormRewrite)
import Clash.Rewrite.StrategyDSL.TH (asRewriteQ)
import Clash.Rewrite.Types (RewriteEnv (..))

import Test.Clash.Rewrite
  ( intTy, intTyCon, kindedTyVar, localId, mkDataCon, parseTyConTy
  , runSingleTransformation, tyVar )

reducePrimR :: NormRewrite
reducePrimR = $(asRewriteQ reducePrim)

boolTy :: Type
boolTy = parseTyConTy "Bool"

-- | @Vec n a@
vecTy :: Type -> Type -> Type
vecTy n a = mkTyConApp (tyConName vecTyCon) [n, a]

-- | A stand-in for @Clash.Sized.Vector.Vec@, with an @Int@ where the
-- constructors have a proof about their length
vecTyCon :: TyCon
vecTyCon = AlgTyCon
  { tyConUniq = 200
  , tyConName = nm
  , tyConKind = mkFunTy typeNatKind (mkFunTy liftedTypeKind liftedTypeKind)
  , tyConArity = 2
  , algTcRhs = DataTyCon [nilCon, consCon]
  , isClassTc = False
  , tyConFamilyInst = Nothing
  }
 where
  nm = mkUnsafeName User "Clash.Sized.Vector.Vec" 200
  vec len elTy = mkTyConApp nm [len, elTy]
  n = kindedTyVar User "n" 201 typeNatKind
  m = kindedTyVar User "m" 202 typeNatKind
  a = tyVar User "a" 203
  resTy = vec (VarTy n) (VarTy a)
  nilCon = mkDataCon "Nil" 204 [n, a] [] [intTy] resTy
  consCon = mkDataCon "Cons" 205 [n, a] [m] [intTy, VarTy a, vec (VarTy m) (VarTy a)] resTy

tyConMap :: TyConMap
tyConMap = UniqMap.fromList [(tyConUniq tc, tc) | tc <- [intTyCon, vecTyCon]]

-- | @map \@Int \@Bool \@0 f@ is a function from an empty vector of @Int@s to an
-- empty vector of @Bool@s, and so must be its reduced form.
partiallyAppliedMapKeepsType :: Assertion
partiallyAppliedMapKeepsType = do
  reduced <- runSingleTransformation env def def reducePrimR mapF
  assertBool "reducePrim did not reduce map" (reduced /= mapF)
  assertEqual "type of the reduced term"
    (showPpr (inferCoreTypeOf tyConMap mapF))
    (showPpr (inferCoreTypeOf tyConMap reduced))
 where
  env0 = def
  env = env0 { _clashEnv = (_clashEnv env0) { envTyConMap = tyConMap } }
  f = localId User "f" 1 (mkFunTy intTy boolTy)
  mapF = mkApps mapPrim
    [Right intTy, Right boolTy, Right (LitTy (NumTy 0)), Left (Var f)]
  a = tyVar User "a" 210
  b = tyVar User "b" 211
  n = kindedTyVar User "n" 212 typeNatKind
  mapPrim = Prim PrimInfo
    { primName = "Clash.Sized.Vector.map"
    , primType =
        ForAllTy a (ForAllTy b (ForAllTy n (
          mkFunTy (mkFunTy (VarTy a) (VarTy b))
            (mkFunTy (vecTy (VarTy n) (VarTy a)) (vecTy (VarTy n) (VarTy b))))))
    , primWorkInfo = WorkVariable
    , primMultiResult = SingleResult
    , primUnfolding = NoUnfolding
    }

tests :: TestTree
tests =
  testGroup "Clash.Tests.Normalize.Transformations.Reduce"
    [ testCase "reducePrim keeps the type of a partially applied map"
        partiallyAppliedMapKeepsType
    ]
