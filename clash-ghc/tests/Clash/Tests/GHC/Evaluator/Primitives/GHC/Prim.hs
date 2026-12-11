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

import GHC.Exts (Int (I#), Int#, Word (W#), Word#, noinline)
import qualified GHC.Exts
import qualified Language.Haskell.TH as TH
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, testCase)

import Clash.Core.Literal (Literal (..))
import Clash.Core.Type (Type)
import Clash.Core.TysPrim
  ( int16PrimTy, int32PrimTy, int64PrimTy, int8PrimTy, intPrimTy, word16PrimTy
  , word32PrimTy, word64PrimTy, word8PrimTy, wordPrimTy )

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

  -- GHC does not specify these shifts, so compare with the primitives
  -- themselves.
  , testGroup "unchecked shifts by -1 and 64 do what the primitive does (#3562)"
      [ testCase "uncheckedIShiftL# by -1" $
          intShift 'GHC.Exts.uncheckedIShiftL# GHC.Exts.uncheckedIShiftL# (-1)
      , testCase "uncheckedIShiftL# by 64" $
          intShift 'GHC.Exts.uncheckedIShiftL# GHC.Exts.uncheckedIShiftL# 64
      , testCase "uncheckedIShiftRA# by -1" $
          intShift 'GHC.Exts.uncheckedIShiftRA# GHC.Exts.uncheckedIShiftRA# (-1)
      , testCase "uncheckedIShiftRA# by 64" $
          intShift 'GHC.Exts.uncheckedIShiftRA# GHC.Exts.uncheckedIShiftRA# 64
      , testCase "uncheckedShiftL# by -1" $
          wordShift 'GHC.Exts.uncheckedShiftL# GHC.Exts.uncheckedShiftL# (-1)
      , testCase "uncheckedShiftL# by 64" $
          wordShift 'GHC.Exts.uncheckedShiftL# GHC.Exts.uncheckedShiftL# 64
      , testCase "uncheckedShiftRL# by -1" $
          wordShift 'GHC.Exts.uncheckedShiftRL# GHC.Exts.uncheckedShiftRL# (-1)
      , testCase "uncheckedShiftRL# by 64" $
          wordShift 'GHC.Exts.uncheckedShiftRL# GHC.Exts.uncheckedShiftRL# 64
      ]

  , testCase "quotRemInt8# gives the quotient and the remainder" $
      apply 'GHC.Exts.quotRemInt8# [int8 (-7), int8 2] (pair int8PrimTy)
        ==> Constructor [Value (Int8Literal (-3)), Value (Int8Literal (-1))]

  , testGroup "a quotRem by zero is undefined as a whole (#3564)"
      [ testCase "quotRemInt#" $
          apply 'GHC.Exts.quotRemInt# [int 5, int 0] (pair intPrimTy)
            ==> Undefined
      , testCase "quotRemInt8#" $
          apply 'GHC.Exts.quotRemInt8# [int8 5, int8 0] (pair int8PrimTy)
            ==> Undefined
      , testCase "quotRemInt16#" $
          apply 'GHC.Exts.quotRemInt16# [int16 5, int16 0] (pair int16PrimTy)
            ==> Undefined
      , testCase "quotRemInt32#" $
          apply 'GHC.Exts.quotRemInt32# [int32 5, int32 0] (pair int32PrimTy)
            ==> Undefined
      , testCase "quotRemWord#" $
          apply 'GHC.Exts.quotRemWord# [word 5, word 0] (pair wordPrimTy)
            ==> Undefined
      , testCase "quotRemWord8#" $
          apply 'GHC.Exts.quotRemWord8# [word8 5, word8 0] (pair word8PrimTy)
            ==> Undefined
      , testCase "quotRemWord16#" $
          apply 'GHC.Exts.quotRemWord16# [word16 5, word16 0]
            (pair word16PrimTy)
            ==> Undefined
      , testCase "quotRemWord32#" $
          apply 'GHC.Exts.quotRemWord32# [word32 5, word32 0]
            (pair word32PrimTy)
            ==> Undefined
      ]

  , testGroup "quotRemWord2# (#3566)"
      [ testCase "divides a number of two words" $
          apply 'GHC.Exts.quotRemWord2# [word 1, word 0, word 3]
            (pair wordPrimTy)
            ==> Constructor
                  [ Value (WordLiteral 6148914691236517205)
                  , Value (WordLiteral 1) ]
      , testCase "a zero divisor gives an undefined result" $
          apply 'GHC.Exts.quotRemWord2# [word 1, word 2, word 0]
            (pair wordPrimTy)
            ==> Undefined
      , testCase "a high word equal to the divisor gives an undefined result" $
          apply 'GHC.Exts.quotRemWord2# [word 3, word 0, word 3]
            (pair wordPrimTy)
            ==> Undefined
      ]

  , testGroup "the quotient of minBound by -1 is undefined (#3568)"
      [ testCase "quotInt8#" $
          apply 'GHC.Exts.quotInt8# [int8 (-128), int8 (-1)] int8PrimTy
            ==> Undefined
      , testCase "quotInt16#" $
          apply 'GHC.Exts.quotInt16# [int16 (-32768), int16 (-1)] int16PrimTy
            ==> Undefined
      , testCase "quotInt32#" $
          apply 'GHC.Exts.quotInt32# [int32 (-2147483648), int32 (-1)]
            int32PrimTy
            ==> Undefined
      , testCase "quotInt64#" $
          apply 'GHC.Exts.quotInt64# [int64 minInt, int64 (-1)] int64PrimTy
            ==> Undefined
      , testCase "quotRemInt8#" $
          apply 'GHC.Exts.quotRemInt8# [int8 (-128), int8 (-1)]
            (pair int8PrimTy)
            ==> Undefined
      , testCase "quotRemInt16#" $
          apply 'GHC.Exts.quotRemInt16# [int16 (-32768), int16 (-1)]
            (pair int16PrimTy)
            ==> Undefined
      , testCase "quotRemInt32#" $
          apply 'GHC.Exts.quotRemInt32# [int32 (-2147483648), int32 (-1)]
            (pair int32PrimTy)
            ==> Undefined
      ]

  , testGroup "indexWordArray# (#3569)"
      [ testCase "reads a word" $
          apply 'GHC.Exts.indexWordArray# [wordArray [1, 2], int 1] wordPrimTy
            ==> Value (WordLiteral 2)
      , testCase "an index past the end gives an undefined result" $
          apply 'GHC.Exts.indexWordArray# [wordArray [1, 2], int 2] wordPrimTy
            ==> Undefined
      , testCase "a negative index gives an undefined result" $
          apply 'GHC.Exts.indexWordArray# [wordArray [1, 2], int (-1)]
            wordPrimTy
            ==> Undefined
      , testCase "an index whose byte offset overflows is undefined" $
          apply 'GHC.Exts.indexWordArray# [wordArray [1, 2], int maxInt]
            wordPrimTy
            ==> Undefined
      ]

  , testGroup "readWordArray# (#3569)"
      [ testCase "reads a word" $
          readWord 1 ==> Value (WordLiteral 2)
      , testCase "an index past the end gives an undefined result" $
          readWord 2 ==> Undefined
      , testCase "a negative index gives an undefined result" $
          readWord (-1) ==> Undefined
      ]

  , testGroup "writes inside a byte array (#3570)"
      [ testCase "writeWordArray#" $
          applyToArray 'GHC.Exts.writeWordArray#
            [mutableWordArray [1, 2], int 1, word 7, realWorld] statePrimTy
            ==> (State, [1, 7])
      , testCase "setByteArray#" $
          applyToArray 'GHC.Exts.setByteArray#
            [mutableWordArray [1, 2], int 8, int 8, int 0, realWorld]
            statePrimTy
            ==> (State, [1, 0])
      , testCase "copyByteArray#" $
          applyToArray 'GHC.Exts.copyByteArray#
            [wordArray [1, 2], int 8, mutableWordArray [3, 4], int 0, int 8
            , realWorld ]
            statePrimTy
            ==> (State, [2, 4])
      -- The bytes of the string become the second word, the first byte lowest.
      , testCase "copyAddrToByteArray#" $
          applyToArray 'GHC.Exts.copyAddrToByteArray#
            [ string "abcdefgh", mutableWordArray [1, 2], int 8, int 8
            , realWorld ]
            statePrimTy
            ==> (State, [1, 0x6867666564636261])
      , testCase "copyAddrToByteArray# of the zero byte that ends the string" $
          applyToArray 'GHC.Exts.copyAddrToByteArray#
            [ string "abcdefg", mutableWordArray [1, 2], int 8, int 8
            , realWorld ]
            statePrimTy
            ==> (State, [1, 0x0067666564636261])
      , testCase "shrinkMutableByteArray#" $
          applyToArray 'GHC.Exts.shrinkMutableByteArray#
            [mutableWordArray [1, 2], int 8, realWorld] statePrimTy
            ==> (State, [1])
      ]

  , testGroup "writes outside a byte array give an undefined result (#3570)"
      [ testCase "writeWordArray# past the end" $
          apply 'GHC.Exts.writeWordArray#
            [mutableWordArray [1, 2], int 2, word 7, realWorld] statePrimTy
            ==> Undefined
      , testCase "writeWordArray# at a negative index" $
          apply 'GHC.Exts.writeWordArray#
            [mutableWordArray [1, 2], int (-1), word 7, realWorld] statePrimTy
            ==> Undefined
      , testCase "setByteArray# past the end" $
          apply 'GHC.Exts.setByteArray#
            [mutableWordArray [1, 2], int 8, int 9, int 0, realWorld]
            statePrimTy
            ==> Undefined
      , testCase "copyByteArray# past the end of the source" $
          apply 'GHC.Exts.copyByteArray#
            [wordArray [1], int 0, mutableWordArray [3, 4], int 0, int 16
            , realWorld ]
            statePrimTy
            ==> Undefined
      , testCase "copyByteArray# past the end of the destination" $
          apply 'GHC.Exts.copyByteArray#
            [wordArray [1, 2], int 0, mutableWordArray [3], int 0, int 16
            , realWorld ]
            statePrimTy
            ==> Undefined
      , testCase "copyAddrToByteArray# past the end of the string" $
          apply 'GHC.Exts.copyAddrToByteArray#
            [string "abcdefg", mutableWordArray [1, 2], int 0, int 9, realWorld]
            statePrimTy
            ==> Undefined
      , testCase "copyAddrToByteArray# past the end of the array" $
          apply 'GHC.Exts.copyAddrToByteArray#
            [string "abcdefghijklmnop", mutableWordArray [1], int 0, int 16
            , realWorld ]
            statePrimTy
            ==> Undefined
      , testCase "shrinkMutableByteArray# to a larger size" $
          apply 'GHC.Exts.shrinkMutableByteArray#
            [mutableWordArray [1], int 16, realWorld] statePrimTy
            ==> Undefined
      ]

  , testGroup "quotInt# and quotRemInt# of minBound by -1 are undefined (#3571)"
      [ testCase "quotInt#" $
          apply 'GHC.Exts.quotInt# [int minInt, int (-1)] intPrimTy
            ==> Undefined
      , testCase "quotRemInt#" $
          apply 'GHC.Exts.quotRemInt# [int minInt, int (-1)] (pair intPrimTy)
            ==> Undefined
      ]
  ]
 where
  maxInt = toInteger (maxBound :: Int)
  minInt = toInteger (minBound :: Int)

-- | The type of an unboxed pair with two fields of this type.
pair :: Type -> Type
pair ty = unboxedTuple [ty, ty]

-- | Check that the evaluator shifts 5 by the amount like the primitive does.
intShift :: TH.Name -> (Int# -> Int# -> Int#) -> Int -> Assertion
intShift name primitive amount =
  apply name [int 5, int (toInteger amount)] intPrimTy
    ==> Value (IntLiteral (toInteger (I# (primitive x shift))))
 where
  !(I# x) = noinline 5
  !(I# shift) = noinline amount

-- | Check that the evaluator shifts 5 by the amount like the primitive does.
wordShift :: TH.Name -> (Word# -> Int# -> Word#) -> Int -> Assertion
wordShift name primitive amount =
  apply name [word 5, int (toInteger amount)] wordPrimTy
    ==> Value (WordLiteral (toInteger (W# (primitive x shift))))
 where
  !(W# x) = noinline 5
  !(I# shift) = noinline amount

-- | Read the word at this index of a mutable array that holds 1 and 2.
readWord :: Integer -> IO Result
readWord index = do
  result <- apply 'GHC.Exts.readWordArray#
    [mutableWordArray [1, 2], int index, realWorld]
    (unboxedTuple [statePrimTy, wordPrimTy])
  pure $ case result of
    Constructor [_state, value] -> value
    other -> other
