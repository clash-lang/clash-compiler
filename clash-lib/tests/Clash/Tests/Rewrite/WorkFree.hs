{-|
  Copyright   :  (C) 2026, QBayLogic B.V.
  License     :  BSD2 (see the file LICENSE)
  Maintainer  :  QBayLogic B.V. <devops@qbaylogic.com>

  Tests for "Clash.Rewrite.WorkFree"
-}

{-# LANGUAGE OverloadedStrings #-}

module Clash.Tests.Rewrite.WorkFree (tests) where

import Control.Monad.Trans.State.Strict (evalState)

import Test.Tasty
import Test.Tasty.HUnit

import Clash.Core.Name (NameSort (User))
import Clash.Core.Term
  ( IsMultiPrim (SingleResult), Pat (DefaultPat, LitPat), PrimInfo (..)
  , PrimUnfolding (NoUnfolding), Term (..), WorkInfo (WorkVariable), mkTmApps )
import Clash.Core.Literal (Literal (IntLiteral))
import Clash.Core.VarEnv (emptyVarEnv)
import Clash.Rewrite.WorkFree (isWorkFree)

import Test.Clash.Rewrite (intFunTy, intTy, intVar)

workFree :: Term -> Bool
workFree e = evalState (isWorkFree id emptyVarEnv e) emptyVarEnv

x, y :: Term
x = intVar User "x" 1
y = intVar User "y" 2

-- | A primitive that does work, unless its arguments are constant
multiply :: Term
multiply = Prim PrimInfo
  { primName = "multiply"
  , primType = intFunTy 2
  , primWorkInfo = WorkVariable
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
    ]
