{-|
  Copyright   :  (C) 2026, QBayLogic B.V.
  License     :  BSD2 (see the file LICENSE)
  Maintainer  :  QBayLogic B.V. <devops@qbaylogic.com>

  Tests for "Clash.Rewrite.WorkFree"
-}

{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}

module Clash.Tests.Rewrite.WorkFree (tests) where

import Control.Monad.Trans.State.Strict (evalState)
import Data.Text (Text)

import Test.Tasty
import Test.Tasty.HUnit

import Clash.Core.Name (NameSort (User), nameUniq)
import Clash.Core.Term
  ( IsMultiPrim (SingleResult), Pat (DefaultPat, LitPat), PrimInfo (..)
  , PrimUnfolding (NoUnfolding), Term (..), WorkInfo (WorkNever, WorkVariable)
  , mkTmApps )
import Clash.Core.Literal (Literal (IntLiteral))
import Clash.Core.TyCon (AlgTyConRhs (NewTyCon), TyCon (..))
import Clash.Core.TysPrim (liftedTypeKind)
import Clash.Core.Type (Type, mkFunTy, mkTyConTy)
import Clash.Core.VarEnv (emptyVarEnv)
import qualified Clash.Data.UniqMap as UniqMap
import Clash.Rewrite.WorkFree (isWorkFree)

import Test.Clash.Rewrite
  (intFunTy, intTy, intTyCon, intVar, localId, mkDataCon, parseTyConName)

workFree :: Term -> Bool
workFree e = evalState (isWorkFree id tcm emptyVarEnv e) emptyVarEnv
 where
  tcm = UniqMap.fromList [(tyConName tc, tc) | tc <- [intTyCon, funcTyCon]]

-- | @newtype Func = MkFunc (Int -> Int)@
funcTyCon :: TyCon
funcTyCon = AlgTyCon
  { tyConUniq = nameUniq name
  , tyConName = name
  , tyConKind = liftedTypeKind
  , tyConArity = 0
  , algTcRhs = NewTyCon con ([], intFunTy 1)
  , isClassTc = False
  , tyConFamilyInst = Nothing
  }
 where
  name = parseTyConName "Func"
  con = mkDataCon "MkFunc" 3 [] [] [intFunTy 1] (mkTyConTy name)

x, y :: Term
x = intVar User "x" 1
y = intVar User "y" 2

-- | A primitive that does work, unless its arguments are constant
multiply :: Term
multiply = primitive "multiply" (intFunTy 2) WorkVariable

-- | A primitive that only does the work of its function argument
zipWith# :: Term
zipWith# = primitive "zipWith" (mkFunTy (intFunTy 2) (intFunTy 2)) WorkNever

primitive :: Text -> Type -> WorkInfo -> Term
primitive name ty workInfo = Prim PrimInfo
  { primName = name
  , primType = ty
  , primWorkInfo = workInfo
  , primMultiResult = SingleResult
  , primUnfolding = NoUnfolding
  }

tests :: TestTree
tests =
  testGroup
    "Clash.Tests.Rewrite.WorkFree"
    [ -- Work in any of the alternatives counts, not only work in the subject
      testCase "case with work in one of its alternatives" $ do
        let caseX a b = Case x intTy [(DefaultPat, a), (LitPat (IntLiteral 0), b)]
        workFree (caseX x y) @?= True
        workFree (caseX (mkTmApps multiply [x, y]) y) @?= False
        workFree (caseX y (mkTmApps multiply [x, y])) @?= False

      -- @(*)@ does no work by itself, but it does in @zipWith (*) x y@
    , testCase "primitive as an argument" $ do
        workFree multiply @?= True
        workFree (mkTmApps zipWith# [multiply, x, y]) @?= False

      -- A function can do work when it is applied, also if its type is a newtype
    , testCase "application of a newtype'd function" $ do
        let f = Var (localId User "f" 3 (mkTyConTy (tyConName funcTyCon)))
        workFree f @?= True
        workFree (App f x) @?= False
    ]
