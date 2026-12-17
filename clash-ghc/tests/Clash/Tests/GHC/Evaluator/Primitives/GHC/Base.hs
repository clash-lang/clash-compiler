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

  , testGroup "eqString of the empty string (#3574)"
      [ testCase "second" $
          apply 'GHC.Base.eqString [boxedString "abc", emptyString] boolTy
            ==> Boolean False
      , testCase "first" $
          apply 'GHC.Base.eqString [emptyString, boxedString "abc"] boolTy
            ==> Boolean False
      , testCase "both" $
          apply 'GHC.Base.eqString [emptyString, emptyString] boolTy
            ==> Boolean True
      , testCase "equal to an empty literal" $
          apply 'GHC.Base.eqString [boxedString "", emptyString] boolTy
            ==> Boolean True
      ]

  , testGroup "eqString of literals that are not ASCII (#3575)"
      [ testCase "equal" $
          evaluate 'GHC.Base.eqString
            [boxedStringUtf8 cafe, boxedStringUtf8 cafe] boolTy
            ==> Boolean True
      , testCase "not equal" $
          evaluate 'GHC.Base.eqString [boxedStringUtf8 cafe, boxedString "cafe"]
            boolTy
            ==> Boolean False
      -- 'boxedString' takes a byte for each character, so "é" is one byte.
      , testCase "equal to the same characters in another encoding" $
          evaluate 'GHC.Base.eqString
            [boxedStringUtf8 cafe, boxedString "caf\233"] boolTy
            ==> Boolean True
      ]
  ]
 where
  minInt = toInteger (minBound :: Int)
  -- The UTF-8 bytes of "café".
  cafe = "caf\195\169"
