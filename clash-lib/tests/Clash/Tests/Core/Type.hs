module Clash.Tests.Core.Type (tests) where

import Test.Tasty
import Test.Tasty.HUnit

import Clash.Core.Name (NameSort (User), nameUniq)
import Clash.Core.TyCon (AlgTyConRhs (DataTyCon), TyCon (..))
import Clash.Core.Type (Type (..), findFunSubst, mkTyConTy)
import Clash.Core.TysPrim (liftedTypeKind)
import qualified Clash.Data.UniqMap as UniqMap

import Test.Clash.Rewrite (intTy, kindedTyVar, parseTyConName, parseTyConTy, tyVar)

tests :: TestTree
tests = testGroup "Clash.Tests.Core.Type"
  [ testCase "Repeated family pattern variable compares forall binder kinds" $ do
      match repArg sourceArg @?= Just repArg
      match sourceArg repArg @?= Just sourceArg
      match repArg (forallAt (familyAt (parseTyConTy "Bool"))) @?= Nothing
  ]
 where
  -- Model a data instance F Int, with representation type RInt.
  familyAt = AppTy (parseTyConTy "F")
  repName = parseTyConName "RInt"
  rep = AlgTyCon
    { tyConUniq = nameUniq repName
    , tyConName = repName
    , tyConKind = liftedTypeKind
    , tyConArity = 0
    , algTcRhs = DataTyCon []
    , isClassTc = False
    , tyConTransparent = False
    , tyConFamilyInst = Just ([], familyAt intTy)
    }

  forallAt k = ForAllTy (kindedTyVar User "a" 1 k) intTy
  repArg = forallAt (mkTyConTy repName)
  sourceArg = forallAt (familyAt intTy)

  -- Match the equation Same x x = x.
  x = VarTy (tyVar User "x" 2)
  match a b = findFunSubst (UniqMap.singletonUnique rep) [([x, x], x)] [a, b]
