{-|
  Copyright   :  (C) 2026, QBayLogic B.V.
  License     :  BSD2 (see the file LICENSE)
  Maintainer  :  QBayLogic B.V. <devops@qbaylogic.com>

  Tests for "Clash.GHC.Evaluator.Primitives.GHC.Classes"
-}

{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

module Clash.Tests.GHC.Evaluator.Primitives.GHC.Classes
  ( tests
  ) where

import qualified GHC.Base
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase)

import Clash.Core.TysPrim (intPrimTy)

import Test.Clash.GHC.Evaluator.Primitive

tests :: TestTree
tests = testGroup "Clash.Tests.GHC.Evaluator.Primitives.GHC.Classes"
  [ testCase "divInt# of minBound by -1 is undefined (#3571)" $
      apply 'GHC.Base.divInt# [int minInt, int (-1)] intPrimTy ==> Undefined
  ]
 where
  minInt = toInteger (minBound :: Int)
