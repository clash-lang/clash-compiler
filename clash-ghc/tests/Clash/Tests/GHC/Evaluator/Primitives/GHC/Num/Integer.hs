{-|
  Copyright   :  (C) 2026, QBayLogic B.V.
  License     :  BSD2 (see the file LICENSE)
  Maintainer  :  QBayLogic B.V. <devops@qbaylogic.com>

  Tests for "Clash.GHC.Evaluator.Primitives.GHC.Num.Integer"
-}

{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

module Clash.Tests.GHC.Evaluator.Primitives.GHC.Num.Integer
  ( tests
  ) where

import qualified GHC.Num.Integer
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase)

import Clash.Core.Literal (Literal (..))
import Clash.Core.TysPrim (integerPrimTy, naturalPrimTy)

import Test.Clash.GHC.Evaluator.Primitive

tests :: TestTree
tests = testGroup "Clash.Tests.GHC.Evaluator.Primitives.GHC.Num.Integer"
  [ testCase "integerDivMod# gives the quotient and the modulus" $
      apply 'GHC.Num.Integer.integerDivMod# [integer (-7), integer 2] pair
        ==> Constructor [Value (IntegerLiteral (-4)), Value (IntegerLiteral 1)]

  , testGroup "a division by zero is undefined as a whole (#3564)"
      [ testCase "integerQuotRem#" $
          apply 'GHC.Num.Integer.integerQuotRem# [integer 5, integer 0] pair
            ==> Undefined
      , testCase "integerDivMod#" $
          apply 'GHC.Num.Integer.integerDivMod# [integer 5, integer 0] pair
            ==> Undefined
      ]

  , testCase "integerToNatural of a negative number is its absolute value (#3565)" $
      apply 'GHC.Num.Integer.integerToNatural [integer (-5)] naturalPrimTy
        ==> Value (NaturalLiteral 5)
  ]
 where
  pair = unboxedTuple [integerPrimTy, integerPrimTy]
