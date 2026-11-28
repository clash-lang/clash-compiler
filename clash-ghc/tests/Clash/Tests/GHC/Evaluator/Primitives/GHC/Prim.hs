{-|
  Copyright   :  (C) 2026, QBayLogic B.V.
  License     :  BSD2 (see the file LICENSE)
  Maintainer  :  QBayLogic B.V. <devops@qbaylogic.com>

  Tests for "Clash.GHC.Evaluator.Primitives.GHC.Prim"
-}

{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

module Clash.Tests.GHC.Evaluator.Primitives.GHC.Prim
  ( tests
  ) where

import qualified GHC.Exts
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase)

import Clash.Core.Literal (Literal (..))
import Clash.Core.TysPrim (intPrimTy)

import Test.Clash.GHC.Evaluator.Primitive

tests :: TestTree
tests = testGroup "Clash.Tests.GHC.Evaluator.Primitives.GHC.Prim"
  [ testCase "+#" $
      apply '(GHC.Exts.+#) [int 2, int 3] intPrimTy ==> Value (IntLiteral 5)

  , testCase "addIntC# reports an overflow" $
      apply 'GHC.Exts.addIntC# [int maxInt, int 1]
        (unboxedTuple [intPrimTy, intPrimTy])
        ==> Constructor [Value (IntLiteral minInt), Value (IntLiteral 1)]
  ]
 where
  maxInt = toInteger (maxBound :: Int)
  minInt = toInteger (minBound :: Int)
