{-|
  Copyright   :  (C) 2026, QBayLogic B.V.
  License     :  BSD2 (see the file LICENSE)
  Maintainer  :  QBayLogic B.V. <devops@qbaylogic.com>

  Tests for "Clash.GHC.Evaluator.Primitives.GHC.Base"
-}

{-# LANGUAGE TemplateHaskellQuotes #-}

module Clash.Tests.GHC.Evaluator.Primitives.GHC.Base
  ( tests
  ) where

import qualified GHC.Base
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase)

import Test.Clash.GHC.Evaluator.Primitive

tests :: TestTree
tests = testGroup "Clash.Tests.GHC.Evaluator.Primitives.GHC.Base"
  [ testGroup "minBound divided by -1 is undefined (#3571)"
      [ testCase "quotInt" $
          apply 'GHC.Base.quotInt [boxedInt minInt, boxedInt (-1)] boxedIntTy
            ==> Undefined
      , testCase "divInt" $
          apply 'GHC.Base.divInt [boxedInt minInt, boxedInt (-1)] boxedIntTy
            ==> Undefined
      ]
  ]
 where
  minInt = toInteger (minBound :: Int)
