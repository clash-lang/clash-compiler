{-|
  Copyright   :  (C) 2026, QBayLogic B.V.
  License     :  BSD2 (see the file LICENSE)
  Maintainer  :  QBayLogic B.V. <devops@qbaylogic.com>

  Tests for "Clash.GHC.Evaluator.Primitives.GHC.Num"
-}

{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

module Clash.Tests.GHC.Evaluator.Primitives.GHC.Num
  ( tests
  ) where

import qualified GHC.Num.Natural
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase)

import Clash.Core.TysPrim (naturalPrimTy)

import Test.Clash.GHC.Evaluator.Primitive

tests :: TestTree
tests = testGroup "Clash.Tests.GHC.Evaluator.Primitives.GHC.Num"
  [ testCase "naturalQuotRem# by zero is undefined as a whole (#3564)" $
      apply 'GHC.Num.Natural.naturalQuotRem# [natural 5, natural 0]
        (unboxedTuple [naturalPrimTy, naturalPrimTy])
        ==> Undefined

  , testGroup "a zero divisor gives an undefined result (#3567)"
      [ testCase "naturalQuot" $
          apply 'GHC.Num.Natural.naturalQuot [natural 5, natural 0]
            naturalPrimTy
            ==> Undefined
      , testCase "naturalRem" $
          apply 'GHC.Num.Natural.naturalRem [natural 5, natural 0] naturalPrimTy
            ==> Undefined
      ]
  ]
