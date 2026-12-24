{-|
  Copyright   :  (C) 2013-2016, University of Twente,
                     2016-2017, Myrtle Software Ltd,
                     2017-2022, Google Inc.,
                     2017-2026, QBayLogic B.V.
  License     :  BSD2 (see the file LICENSE)
  Maintainer  :  QBayLogic B.V. <devops@qbaylogic.com>
-}

{-# LANGUAGE MagicHash #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE ViewPatterns #-}

module Clash.GHC.Evaluator.Primitives.GHC.Num.BigNat
  ( primitives
  ) where

import qualified Data.Primitive.ByteArray as BA
import           Data.Text           (Text)
import GHC.Exts (Word (W#))
import GHC.Num.BigNat
  ( BigNat (unBigNat), bigNatClearBit#, bigNatCompare, bigNatComplementBit#
  , bigNatEq#, bigNatFromWord#, bigNatSetBit#, bigNatZero)
import GHC.Num.Integer (Integer (..))

import           Clash.Core.Evaluator.Types
import           Clash.Core.Literal  (Literal (..))
import Clash.Core.Term (Term (..))
import Clash.Core.TyCon (tyConDataCons)
import Clash.Core.Type (TypeView (..), splitFunForallTy, tyView)
import qualified Clash.Data.UniqMap as UniqMap
import Clash.Util (textNameLit)

import Clash.GHC.Evaluator.Primitive.Util

primitives :: [(Text, PrimStep)]
primitives =
  [ primStepEntry $(textNameLit 'GHC.Num.BigNat.bigNatEq#) $ \case
      PrimStepContext{..}
        | [ Lit (ByteArrayLiteral (BA.ByteArray i))
          , Lit (ByteArrayLiteral (BA.ByteArray j))] <- args
        -> reduce (Literal (IntLiteral (IS (bigNatEq# i j))))
      _ -> Nothing

  , primStepEntry $(textNameLit 'GHC.Num.BigNat.bigNatCompare) $ \case
      PrimStepContext{..}
        | [ Lit (ByteArrayLiteral (BA.ByteArray i))
          , Lit (ByteArrayLiteral (BA.ByteArray j))] <- args
        , (_, tyView -> TyConApp orderingTcNm []) <- splitFunForallTy ty
        , Just orderingTc <- UniqMap.lookup orderingTcNm tcm
        , [ltDc, eqDc, gtDc] <- tyConDataCons orderingTc
        -> reduce . Data $ case bigNatCompare i j of
             LT -> ltDc
             EQ -> eqDc
             GT -> gtDc
      _ -> Nothing

  , primStepEntry $(textNameLit 'GHC.Num.BigNat.bigNatZero) $ \case
      PrimStepContext{..}
        | TyConApp bigNatTcNm [] <- tyView ty
        , Just bigNatTc <- UniqMap.lookup bigNatTcNm tcm
        , [bigNatDc] <- tyConDataCons bigNatTc
        -> reduce (App (Data bigNatDc) (Literal (ByteArrayLiteral (BA.ByteArray (unBigNat bigNatZero)))))
      _ -> Nothing

  , primStepEntry $(textNameLit 'GHC.Num.BigNat.bigNatFromWord#) $ \case
      PrimStepContext{..}
        | [Lit (WordLiteral (fromInteger -> W# w))] <- args
        -> reduce (Literal (ByteArrayLiteral (BA.ByteArray (bigNatFromWord# w))))
      _ -> Nothing

  , bitEntry $(textNameLit 'GHC.Num.BigNat.bigNatSetBit#)
      (\n i -> BA.ByteArray (bigNatSetBit# n i))
  , bitEntry $(textNameLit 'GHC.Num.BigNat.bigNatClearBit#)
      (\n i -> BA.ByteArray (bigNatClearBit# n i))
  , bitEntry $(textNameLit 'GHC.Num.BigNat.bigNatComplementBit#)
      (\n i -> BA.ByteArray (bigNatComplementBit# n i))
  ]
 where
  bitEntry name f = primStepEntry name $ \case
    PrimStepContext{..}
      | [ Lit (ByteArrayLiteral (BA.ByteArray n))
        , Lit (WordLiteral (fromInteger -> W# i))] <- args
      -> reduce (Literal (ByteArrayLiteral (f n i)))
    _ -> Nothing
