{-|
  Copyright   :  (C) 2013-2016, University of Twente,
                     2016-2017, Myrtle Software Ltd,
                     2017-2022, Google Inc.,
                     2017-2026, QBayLogic B.V.
  License     :  BSD2 (see the file LICENSE)
  Maintainer  :  QBayLogic B.V. <devops@qbaylogic.com>
-}

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE ViewPatterns #-}

{-# OPTIONS_GHC -Wno-incomplete-uni-patterns #-}

module Clash.GHC.Evaluator.Primitives.GHC.Num.Natural
  ( primitives
  ) where

import Data.Bits (testBit)
import qualified Data.Primitive.ByteArray as BA
import           Data.Text           (Text)
import GHC.Exts (Word (W#))
import GHC.Num.Natural
  ( naturalAnd, naturalBit#, naturalFromBigNat#, naturalOr, naturalSubUnsafe
  , naturalTestBit#, naturalXor)

import           Clash.Core.Evaluator.Types
import           Clash.Core.Literal  (Literal (..))
import Clash.Core.Term (Term (..))
import Clash.Core.Type (splitFunForallTy)
import Clash.Util (textNameLit)

import Clash.GHC.Evaluator.Primitive.Util

primitives :: [(Text, PrimStep)]
primitives =
  [ primStepEntry $(textNameLit 'GHC.Num.Natural.naturalSubUnsafe) $ \case
      PrimStepContext{..}
        | Just (i,j) <- naturalLiterals args
        ->
         let nTy = snd (splitFunForallTy ty) in
         reduce (checkNaturalRange nTy [i, j] (\[i', j'] ->
          naturalToNaturalLiteral (naturalSubUnsafe i' j')))
      _ -> Nothing

  , primStepEntry $(textNameLit 'GHC.Num.Natural.naturalFromBigNat#) $ \case
      PrimStepContext{..}
        | [Lit (ByteArrayLiteral (BA.ByteArray n))] <- args
        -> reduce (naturalToNaturalLiteral (naturalFromBigNat# n))
      _ -> Nothing

  , primStepEntry $(textNameLit 'GHC.Num.Natural.naturalBit#) $ \case
      PrimStepContext{..}
        | [Lit (WordLiteral (fromInteger -> W# i))] <- args
        -> reduce (naturalToNaturalLiteral (naturalBit# i))
      _ -> Nothing

  , primStepEntry $(textNameLit 'GHC.Num.Natural.naturalTestBit#) $ \case
      PrimStepContext{..}
        | [naturalLiteral -> Just n, Lit (WordLiteral i)] <- args
        -> reduce (boolToIntLiteral (testBit n (fromInteger i)))
      _ -> Nothing

  , bitwiseEntry $(textNameLit 'GHC.Num.Natural.naturalAnd) naturalAnd
  , bitwiseEntry $(textNameLit 'GHC.Num.Natural.naturalOr) naturalOr
  , bitwiseEntry $(textNameLit 'GHC.Num.Natural.naturalXor) naturalXor

  , primStepEntry "GHC.Num.Natural.$wnaturalSignum" $ \case
      PrimStepContext{..}
        | [i] <- naturalLiterals' args
        -> reduce (Literal (WordLiteral (signum i)))
      _ -> Nothing

  ]
 where
  bitwiseEntry name f = primStepEntry name $ \case
    PrimStepContext{..}
      | Just (i,j) <- naturalLiterals args
      -> reduce (naturalToNaturalLiteral (f (fromInteger i) (fromInteger j)))
    _ -> Nothing
