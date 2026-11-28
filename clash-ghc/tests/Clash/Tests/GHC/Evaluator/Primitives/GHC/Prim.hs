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
import Clash.Core.TysPrim (intPrimTy, word64PrimTy, wordPrimTy)

import Test.Clash.GHC.Evaluator.Primitive

tests :: TestTree
tests = testGroup "Clash.Tests.GHC.Evaluator.Primitives.GHC.Prim"
  [ testCase "+#" $
      apply '(GHC.Exts.+#) [int 2, int 3] intPrimTy ==> Value (IntLiteral 5)

  , testCase "addIntC# reports an overflow" $
      apply 'GHC.Exts.addIntC# [int maxInt, int 1]
        (unboxedTuple [intPrimTy, intPrimTy])
        ==> Constructor [Value (IntLiteral minInt), Value (IntLiteral 1)]

  , testGroup "ctz8#, ctz16# and ctz32# count within their width (#3559)"
      [ testCase "ctz8# 0" $
          apply 'GHC.Exts.ctz8# [word 0] wordPrimTy ==> Value (WordLiteral 8)
      , testCase "ctz8# 0x100" $
          apply 'GHC.Exts.ctz8# [word 0x100] wordPrimTy ==> Value (WordLiteral 8)
      , testCase "ctz8# 0x0C" $
          apply 'GHC.Exts.ctz8# [word 0x0C] wordPrimTy ==> Value (WordLiteral 2)
      , testCase "ctz16# 0" $
          apply 'GHC.Exts.ctz16# [word 0] wordPrimTy ==> Value (WordLiteral 16)
      , testCase "ctz16# 0x10000" $
          apply 'GHC.Exts.ctz16# [word 0x10000] wordPrimTy ==> Value (WordLiteral 16)
      , testCase "ctz16# 0x0C00" $
          apply 'GHC.Exts.ctz16# [word 0x0C00] wordPrimTy ==> Value (WordLiteral 10)
      , testCase "ctz32# 0" $
          apply 'GHC.Exts.ctz32# [word 0] wordPrimTy ==> Value (WordLiteral 32)
      , testCase "ctz32# 0x100000000" $
          apply 'GHC.Exts.ctz32# [word 0x100000000] wordPrimTy ==> Value (WordLiteral 32)
      , testCase "ctz32# 0x000C0000" $
          apply 'GHC.Exts.ctz32# [word 0x000C0000] wordPrimTy ==> Value (WordLiteral 18)
      ]

  , testGroup "the result of a Word64# primitive is a Word64# literal (#3560)"
      [ testCase "byteSwap64#" $
          apply 'GHC.Exts.byteSwap64# [word64 1] word64PrimTy
            ==> Value (Word64Literal 0x0100000000000000)
      , testCase "bitReverse64#" $
          apply 'GHC.Exts.bitReverse64# [word64 1] word64PrimTy
            ==> Value (Word64Literal 0x8000000000000000)
      ]

  , testCase "uncheckedShiftL# drops the bits it shifts out (#3561)" $
      apply 'GHC.Exts.uncheckedShiftL# [word 2, int 63] wordPrimTy
        ==> Value (WordLiteral 0)
  ]
 where
  maxInt = toInteger (maxBound :: Int)
  minInt = toInteger (minBound :: Int)
