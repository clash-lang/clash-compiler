{-# LANGUAGE OverloadedStrings #-}

module Clash.Tests.Core.Type (tests) where

import Test.Tasty
import Test.Tasty.HUnit

import Clash.Annotations.SynthesisAttributes (Attr (BoolAttr))
import Clash.Core.Name (NameSort (User), nameUniq)
import Clash.Core.TyCon (AlgTyConRhs (DataTyCon, NewTyCon), TyCon (..))
import Clash.Core.Type
  (Type (..), findFunSubst, mkFunTy, mkTyConApp, mkTyConTy, normalizeType)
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
  , testCase "normalizeType unwraps nested newtypes" $
      normalize (idAt (idAt intTy)) @?= intTy
  , testCase "normalizeType stops on recursive newtypes" $ do
      normalize sTy @?= box sTy
      normalize tTy @?= pair tTy tTy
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
    normalizeType $ UniqMap.fromList
      [ (tyConName tc, tc)
      | tc <- [wrap, intTyCon, boxTc, pairTc, idTc, sTc, tTc] ]
  attrs = [BoolAttr "keep" True]

  algTyCon nm arity rhs = AlgTyCon
    { tyConUniq = nameUniq nm
    , tyConName = nm
    , tyConKind = foldr mkFunTy liftedTypeKind (replicate arity liftedTypeKind)
    , tyConArity = arity
    , algTcRhs = rhs
    , isClassTc = False
    , tyConFamilyInst = Nothing
    }
  newtypeTc nm dcNm dcUniq tvs rhs =
    algTyCon nm (length tvs) $ NewTyCon
      (mkDataCon dcNm dcUniq tvs [] [rhs] (mkTyConApp nm (map VarTy tvs)))
      (tvs, rhs)

  -- Model data Box a, data Pair a b and newtype Id a = MkId a
  boxName = parseTyConName "Box"
  boxTc = algTyCon boxName 1 (DataTyCon [])
  box t = mkTyConApp boxName [t]
  pairName = parseTyConName "Pair"
  pairTc = algTyCon pairName 2 (DataTyCon [])
  pair t1 t2 = mkTyConApp pairName [t1, t2]
  idName = parseTyConName "Id"
  idTv = tyVar User "a" 10
  idTc = newtypeTc idName "MkId" 11 [idTv] (VarTy idTv)
  idAt t = mkTyConApp idName [t]

  -- Model newtype S = MkS (Box S)
  sName = parseTyConName "S"
  sTy = mkTyConTy sName
  sTc = newtypeTc sName "MkS" 12 [] (box sTy)

  -- Model newtype T = MkT (Pair T T)
  tName = parseTyConName "T"
  tTy = mkTyConTy tName
  tTc = newtypeTc tName "MkT" 13 [] (pair tTy tTy)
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
