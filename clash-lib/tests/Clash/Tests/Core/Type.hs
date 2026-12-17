{-# LANGUAGE OverloadedStrings #-}

module Clash.Tests.Core.Type (tests) where

import Test.Tasty
import Test.Tasty.HUnit

import Clash.Annotations.SynthesisAttributes (Attr (BoolAttr))
import Clash.Core.Name (NameSort (User), nameUniq)
import Clash.Core.TyCon (AlgTyConRhs (DataTyCon, NewTyCon), TyCon (..))
import Clash.Core.Type (Type (..), findFunSubst, mkFunTy, mkTyConTy, normalizeType)
import Clash.Core.TysPrim (liftedTypeKind)
import qualified Clash.Data.UniqMap as UniqMap

import Test.Clash.Rewrite
  (intTy, intTyCon, kindedTyVar, mkDataCon, parseTyConName, parseTyConTy, tyVar)

tests :: TestTree
tests = testGroup "Clash.Tests.Core.Type"
  [ testCase "Repeated family pattern variable compares forall binder kinds" $ do
      match repArg sourceArg @?= Just repArg
      match sourceArg repArg @?= Just sourceArg
      match repArg (forallAt (familyAt (parseTyConTy "Bool"))) @?= Nothing
  , testCase "normalizeType normalizes under annotations" $
      normalize (AnnType attrs wrapTy) @?= AnnType attrs intTy
  , testCase "normalizeType normalizes arguments of type variables" $
      normalize (AppTy f wrapTy) @?= AppTy f intTy
  ]
 where
  -- Model newtype Wrap = MkWrap Int
  wrapName = parseTyConName "Wrap"
  wrapTy = mkTyConTy wrapName
  wrap = AlgTyCon
    { tyConUniq = nameUniq wrapName
    , tyConName = wrapName
    , tyConKind = liftedTypeKind
    , tyConArity = 0
    , algTcRhs = NewTyCon (mkDataCon "MkWrap" 3 [] [] [intTy] wrapTy) ([], intTy)
    , isClassTc = False
    , tyConFamilyInst = Nothing
    }
  normalize =
    normalizeType (UniqMap.fromList [(wrapName, wrap), (tyConName intTyCon, intTyCon)])
  attrs = [BoolAttr "keep" True]
  f = VarTy (kindedTyVar User "f" 4 (mkFunTy liftedTypeKind liftedTypeKind))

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
    , tyConFamilyInst = Just ([], familyAt intTy)
    }

  forallAt k = ForAllTy (kindedTyVar User "a" 1 k) intTy
  repArg = forallAt (mkTyConTy repName)
  sourceArg = forallAt (familyAt intTy)

  -- Match the equation Same x x = x.
  x = VarTy (tyVar User "x" 2)
  match a b = findFunSubst (UniqMap.singletonUnique rep) [([x, x], x)] [a, b]
