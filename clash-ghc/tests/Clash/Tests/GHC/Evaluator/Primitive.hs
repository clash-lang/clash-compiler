{-|
  Copyright   :  (C) 2026, QBayLogic B.V.
  License     :  BSD2 (see the file LICENSE)
  Maintainer  :  QBayLogic B.V. <devops@qbaylogic.com>

  Tests for "Clash.GHC.Evaluator.Primitive"
-}

{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

module Clash.Tests.GHC.Evaluator.Primitive
  ( tests
  ) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase)

import Clash.Core.TysPrim (integerPrimTy)
import qualified Clash.Sized.Internal.BitVector as BitVector
import qualified Clash.Sized.Internal.Signed as Signed
import qualified Clash.Sized.Internal.Unsigned as Unsigned

import Test.Clash.GHC.Evaluator.Primitive

tests :: TestTree
tests = testGroup "Clash.Tests.GHC.Evaluator.Primitive"
  [ testGroup "fromInteger# of an undefined Integer is undefined (#3563)"
      [ testCase "BitVector" $
          apply 'BitVector.fromInteger# [natural 8, natural 0, undefinedInteger]
            resultTy
            ==> Undefined
      , testCase "Bit" $
          apply 'BitVector.fromInteger## [word 0, undefinedInteger] resultTy
            ==> Undefined
      , testCase "Signed" $
          apply 'Signed.fromInteger# [natural 8, undefinedInteger] resultTy
            ==> Undefined
      , testCase "Unsigned" $
          apply 'Unsigned.fromInteger# [natural 8, undefinedInteger] resultTy
            ==> Undefined
      ]
  ]
 where
  undefinedInteger = undefinedOf integerPrimTy
  -- The evaluator does not look at the type of the result here, so any type
  -- will do.
  resultTy = integerPrimTy
