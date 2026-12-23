{-# LANGUAGE NumericUnderscores #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TypeFamilies #-}

{-# OPTIONS_GHC -fplugin=GHC.TypeLits.Extra.Solver #-}
{-# OPTIONS_GHC -fplugin=GHC.TypeLits.Normalise #-}
{-# OPTIONS_GHC -fplugin=GHC.TypeLits.KnownNat.Solver #-}

module Clash.Tests.Resize (tests, main) where

import Clash.Prelude (Unsigned, Signed, BitVector, Index, pack, unpack)
import Clash.Promoted.Nat (SNat(..))
import Clash.XException (XException, isX)
import Control.DeepSeq (NFData)
import Control.Exception (SomeException, try, evaluate)
import Data.Either (isLeft, isRight)
import Data.Proxy (Proxy(Proxy))
import Data.String.Interpolate (__i)
import GHC.TypeNats (KnownNat, SomeNat(..), type (<=), type (+), Nat, someNatVal)
import Hedgehog ((===))
import Numeric.Natural (Natural)
import Test.Tasty (TestTree, testGroup, defaultMain)
import Test.Tasty.AssertGhc (Expected (..), testCaseGhc)
import Test.Tasty.Hedgehog (testPropertyNamed)
import Test.Tasty.QuickCheck (testProperty, discard, ioProperty, counterexample)

import qualified Clash.Class.Resize as Resize
import qualified Hedgehog as H
import qualified Hedgehog.Gen as Gen
import qualified Hedgehog.Range as Range
import qualified Test.Tasty.QuickCheck as Q

withSomeSNat :: Natural -> (forall (n :: Nat). SNat n -> r) -> r
withSomeSNat n f = case someNatVal n of
  SomeNat (_ :: Proxy n) -> f (SNat @n)

-- | Anything that's in bounds should not cause an error
indexProp ::
  forall a b.
  ((a <= b), KnownNat a, KnownNat b) =>
  Proxy b -> Index a -> Bool
indexProp Proxy v =
  Resize.resize v == Resize.checkedResize @a @b v

-- | Anything that's out of bounds should cause an error
indexFailProp ::
  forall a b.
  ((b <= a), KnownNat a, KnownNat b) =>
  Proxy b -> Index a -> Q.Property
indexFailProp Proxy v =
  let checked = Resize.checkedResize @a @b v in
  if toInteger v > toInteger (maxBound @(Index b)) then
    expectExceptionNoX checked
  else
    discard

maybeResizePropT ::
  forall f a b .
  ( Integral (f a)
  , Bounded (f a)
  , Show (f a)
  , Integral (f b)
  , Bounded (f b)
  , Show (f b)
  , Resize.Resize f
  , KnownNat a
  , KnownNat b
  ) =>
  Proxy (f a) ->
  Proxy (f b) ->
  H.PropertyT IO ()
maybeResizePropT _ _ = do
  let
    minFa = fromIntegral (minBound @(f a)) :: Integer
    maxFa = fromIntegral (maxBound @(f a)) :: Integer
    minFb = fromIntegral (minBound @(f b)) :: Integer
    maxFb = fromIntegral (maxBound @(f b)) :: Integer

  H.footnote $ "minFa: " <> show minFa
  H.footnote $ "maxFa: " <> show maxFa
  H.footnote $ "minFb: " <> show minFb
  H.footnote $ "maxFb: " <> show maxFb

  input <- H.forAll $ Gen.integral (Range.constant minFa maxFa)
  let output = Resize.maybeResize @a @b @f (fromIntegral input)
  if minFb <= input && input <= maxFb
  then output === Just (fromIntegral input)
  else output === Nothing

maybeResizeUnsignedProp :: H.Property
maybeResizeUnsignedProp = H.property $ do
  a <- H.forAll $ Gen.integral (Range.linear 0 100)
  b <- H.forAll $ Gen.integral (Range.linear 0 100)
  withSomeSNat a $ \(SNat :: SNat a) -> do
    withSomeSNat b $ \(SNat :: SNat b) -> do
      maybeResizePropT @Unsigned @a @b Proxy Proxy

maybeResizeSignedProp :: H.Property
maybeResizeSignedProp = H.property $ do
  a <- H.forAll $ Gen.integral (Range.linear 0 100)
  b <- H.forAll $ Gen.integral (Range.linear 0 100)
  withSomeSNat a $ \(SNat :: SNat a) -> do
    withSomeSNat b $ \(SNat :: SNat b) -> do
      maybeResizePropT @Signed @a @b Proxy Proxy

maybeResizeIndexProp :: H.Property
maybeResizeIndexProp = H.property $ do
  a <- H.forAll $ Gen.integral (Range.linear 1 (2^(128::Natural)))
  b <- H.forAll $ Gen.integral (Range.linear 1 (2^(128::Natural)))
  withSomeSNat a $ \(SNat :: SNat a) -> do
    withSomeSNat b $ \(SNat :: SNat b) -> do
      maybeResizePropT @Index @a @b Proxy Proxy

maybeResizeBitVectorProp :: H.Property
maybeResizeBitVectorProp = H.property $ do
  a <- H.forAll $ Gen.integral (Range.linear 0 100)
  b <- H.forAll $ Gen.integral (Range.linear 0 100)
  withSomeSNat a $ \(SNat :: SNat a) -> do
    withSomeSNat b $ \(SNat :: SNat b) -> do
      maybeResizePropT @BitVector @a @b Proxy Proxy

maybeTruncatePropT ::
  forall f a b .
  ( Integral (f a)
  , Bounded (f a)
  , Show (f a)
  , Integral (f (a + b))
  , Bounded (f (a + b))
  , Show (f (a + b))
  , Resize.Resize f
  , KnownNat a
  , KnownNat b
  ) =>
  Proxy (f a) ->
  Proxy (f (a + b)) ->
  H.PropertyT IO ()
maybeTruncatePropT _ _ = do
  let
    minFa = fromIntegral (minBound @(f a)) :: Integer
    maxFa = fromIntegral (maxBound @(f a)) :: Integer
    minFab = fromIntegral (minBound @(f (a + b))) :: Integer
    maxFab = fromIntegral (maxBound @(f (a + b))) :: Integer

  H.footnote $ "minFa: " <> show minFa
  H.footnote $ "maxFa: " <> show maxFa
  H.footnote $ "minFab: " <> show minFab
  H.footnote $ "maxFab: " <> show maxFab

  input <- H.forAll $ Gen.integral (Range.constant minFa maxFa)
  let output = Resize.maybeTruncateB @a @b @f (fromIntegral input)
  if minFab <= input && input <= maxFab
  then output === Just (fromIntegral input)
  else output === Nothing

maybeTruncateUnsignedProp :: H.Property
maybeTruncateUnsignedProp = H.property $ do
  a <- H.forAll $ Gen.integral (Range.linear 0 100)
  b <- H.forAll $ Gen.integral (Range.linear 0 100)
  withSomeSNat a $ \(SNat :: SNat a) -> do
    withSomeSNat b $ \(SNat :: SNat b) -> do
      maybeTruncatePropT @Unsigned @a @b Proxy Proxy

maybeTruncateSignedProp :: H.Property
maybeTruncateSignedProp = H.property $ do
  a <- H.forAll $ Gen.integral (Range.linear 0 100)
  b <- H.forAll $ Gen.integral (Range.linear 0 100)
  withSomeSNat a $ \(SNat :: SNat a) -> do
    withSomeSNat b $ \(SNat :: SNat b) -> do
      maybeTruncatePropT @Signed @a @b Proxy Proxy

maybeTruncateIndexProp :: H.Property
maybeTruncateIndexProp = H.property $ do
  a <- H.forAll $ Gen.integral (Range.linear 1 (2^(128::Natural)))
  b <- H.forAll $ Gen.integral (Range.linear 1 (2^(128::Natural)))
  withSomeSNat a $ \(SNat :: SNat a) -> do
    withSomeSNat b $ \(SNat :: SNat b) -> do
      maybeTruncatePropT @Index @a @b Proxy Proxy

maybeTruncateBitVectorProp :: H.Property
maybeTruncateBitVectorProp = H.property $ do
  a <- H.forAll $ Gen.integral (Range.linear 0 100)
  b <- H.forAll $ Gen.integral (Range.linear 0 100)
  withSomeSNat a $ \(SNat :: SNat a) -> do
    withSomeSNat b $ \(SNat :: SNat b) -> do
      maybeTruncatePropT @BitVector @a @b Proxy Proxy

-- | 'Resize.resize' and 'Resize.truncateB' on 'Index' drop the most
-- significant bits, like going through 'BitVector'. Both are undefined when
-- the remaining bits are out of bounds for the result type.
indexViaBitsPropT ::
  forall n m.
  (KnownNat n, KnownNat m) =>
  (Index n -> Index m) ->
  H.PropertyT IO ()
indexViaBitsPropT f = do
  input <- H.forAll $ Gen.integral (Range.constant minBound (maxBound @(Index n)))
  let
    actual = isX (f input)
    expected = isX (unpack @(Index m) (Resize.resize (pack input)))
  H.cover 5 "in bounds" (isRight expected)
  H.cover 5 "out of bounds" (isLeft expected)
  either (const Nothing) Just actual === either (const Nothing) Just expected

genIndexSizes :: H.Gen (Natural, Natural)
genIndexSizes = do
  n <- genIndexSize 1
  m <- Gen.choice [genIndexSize 0, Gen.integral (Range.linear 0 (2 * n))]
  pure (n, m)
 where
  -- Up to 130 bits, so values span multiple machine words
  genIndexSize lo = do
    width <- Gen.integral (Range.linear 0 (130 :: Natural))
    Gen.integral (Range.linear lo (max lo (2 ^ width)))

resizeIndexViaBitsProp :: H.Property
resizeIndexViaBitsProp = H.property $ do
  (n, m) <- H.forAll genIndexSizes
  withSomeSNat n $ \(SNat :: SNat n) -> do
    withSomeSNat m $ \(SNat :: SNat m) -> do
      indexViaBitsPropT @n @m Resize.resize

truncateIndexViaBitsProp :: H.Property
truncateIndexViaBitsProp = H.property $ do
  (n, m) <- H.forAll genIndexSizes
  withSomeSNat (min n m) $ \(SNat :: SNat a) -> do
    withSomeSNat (max n m - min n m) $ \(SNat :: SNat b) -> do
      indexViaBitsPropT @(a + b) @a (Resize.truncateB @Index @a @b)

-- | Compile @signExtend (0 :: t 4) :: t 8@ for type constructor /t/
signExtendCase :: String -> Expected -> TestTree
signExtendCase t =
  testCaseGhc t
    [__i|
      import Clash.Prelude
      test :: #{t} 8
      test = signExtend (0 :: #{t} 4)
    |]

signExtendUnsignedErrors :: String -> [String]
signExtendUnsignedErrors t =
  [ "'signExtend' is not defined for unsigned type '" <> t <> "', as it has no sign bit."
  , "Possible fix: use 'zeroExtend' or 'extend' to add zeros in front of the MSB."
  ]

-- | Succeed if evaluating leads to a non-XException Exception
expectExceptionNoX :: (Show a, NFData a) => a -> Q.Property
expectExceptionNoX a0 = ioProperty $ do
  a1 <- try @SomeException (try @XException (evaluate a0))
  pure $
    counterexample
      ("Expected non-XException Exception, got: " <> show a1)
      (isLeft a1)

tests :: TestTree
tests = testGroup "Resize"
  [ testGroup "checkedResize"
    [ testProperty "indexProp @17 @19" (indexProp @17 @19 Proxy)
    , testProperty "indexProp @19 @19" (indexProp @19 @19 Proxy)
    , testProperty "indexFailProp @37 @7" (indexFailProp @37 @7 Proxy)
    , testPropertyNamed "maybeResizeUnsignedProp" "maybeResizeUnsignedProp" maybeResizeUnsignedProp
    , testPropertyNamed "maybeResizeSignedProp" "maybeResizeSignedProp" maybeResizeSignedProp
    , testPropertyNamed "maybeResizeIndexProp" "maybeResizeIndexProp" maybeResizeIndexProp
    , testPropertyNamed "maybeResizeBitVectorProp" "maybeResizeBitVectorProp" maybeResizeBitVectorProp
    , testPropertyNamed "maybeTruncateUnsignedProp" "maybeTruncateUnsignedProp" maybeTruncateUnsignedProp
    , testPropertyNamed "maybeTruncateSignedProp" "maybeTruncateSignedProp" maybeTruncateSignedProp
    , testPropertyNamed "maybeTruncateIndexProp" "maybeTruncateIndexProp" maybeTruncateIndexProp
    , testPropertyNamed "maybeTruncateBitVectorProp" "maybeTruncateBitVectorProp" maybeTruncateBitVectorProp
    ]
  , testGroup "Index"
    [ testPropertyNamed "resizeIndexViaBitsProp" "resizeIndexViaBitsProp" resizeIndexViaBitsProp
    , testPropertyNamed "truncateIndexViaBitsProp" "truncateIndexViaBitsProp" truncateIndexViaBitsProp
    ]
  , testGroup "signExtend"
    [ signExtendCase "Signed" ExpectSuccess
    , signExtendCase "Unsigned" (ExpectFailure (signExtendUnsignedErrors "Unsigned"))
    , signExtendCase "Index" (ExpectFailure (signExtendUnsignedErrors "Index"))
    , signExtendCase "BitVector" $ ExpectFailure $
        signExtendUnsignedErrors "BitVector" <>
        [ "Possible fix: to repeat the MSB, convert to 'Signed' first: pack (signExtend (unpack x :: Signed n))" ]
    , testCaseGhc "SignedResize implies Resize"
        [__i|
          import Clash.Prelude
          test :: (SignedResize f, KnownNat n) => f n -> f (1 + n)
          test = extend
        |]
        ExpectSuccess
    ]
  ]

main :: IO ()
main = defaultMain
  -- $ adjustOption (\_ -> HedgehogTestLimit (Just 1_000_000))
  $ tests
