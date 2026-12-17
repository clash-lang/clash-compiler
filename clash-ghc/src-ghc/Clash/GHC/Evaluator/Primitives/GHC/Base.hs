{-|
  Copyright   :  (C) 2013-2016, University of Twente,
                     2016-2017, Myrtle Software Ltd,
                     2017-2022, Google Inc.,
                     2017-2026, QBayLogic B.V.
  License     :  BSD2 (see the file LICENSE)
  Maintainer  :  QBayLogic B.V. <devops@qbaylogic.com>
-}

{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskell #-}

module Clash.GHC.Evaluator.Primitives.GHC.Base
  ( primitives
  ) where

import           Control.DeepSeq     (force)
import           Control.Exception   (evaluate)
import qualified Data.ByteString     as BS
import qualified Data.ByteString.Char8 as Char8
import           Data.Either         (lefts)
import           Data.Text           (Text)
import           GHC.Exts            (Addr#, Ptr (Ptr))
import           System.IO.Unsafe    (unsafeDupablePerformIO)

import           Clash.Core.DataCon  (DataCon (dcTag))
import           Clash.Core.Evaluator.Types
import           Clash.Core.Literal  (Literal (..))
import Clash.Core.Term (PrimInfo (primName), Term (..))
import Clash.Util (textNameLit)

import qualified GHC.Base
import qualified GHC.CString

import Clash.GHC.Evaluator.Primitive.Util

primitives :: [(Text, PrimStep)]
primitives =
  [ primStepEntry $(textNameLit 'GHC.Base.eqString) $ \case
      PrimStepContext{..}
        | [string -> Just s1, string -> Just s2] <- args
        -> reduce (boolToBoolLiteral tcm ty (s1 == s2))
        where
          string = \case
            PrimVal unpack _ [Lit (StringLiteral bytes)]
              | primName unpack == $(textNameLit 'GHC.CString.unpackCString#)
              -> Just (unpackLiteral GHC.CString.unpackCString# bytes)
              | primName unpack == $(textNameLit 'GHC.CString.unpackCStringUtf8#)
              -> Just (unpackLiteral GHC.CString.unpackCStringUtf8# bytes)
            DC constructor fields
              | dcTag constructor == 1, null (lefts fields) -> Just ""
            _ -> Nothing
      _ -> Nothing

  , primStepEntry $(textNameLit 'GHC.Base.quotInt) $ \case
      PrimStepContext{..}
        | [ DC intDc [Left (Literal (IntLiteral i))]
          , DC _     [Left (Literal (IntLiteral j))]
          ] <- args
        -> reduce $ catchArithException $ App (Data intDc)
             (Literal (IntLiteral (toInteger (fromInteger i `quot` fromInteger j :: Int))))
      _ -> Nothing

  , primStepEntry $(textNameLit 'GHC.Base.remInt) $ \case
      PrimStepContext{..}
        | [ DC intDc [Left (Literal (IntLiteral i))]
          , DC _     [Left (Literal (IntLiteral j))]
          ] <- args
        -> reduce (catchDivByZero (App (Data intDc) (Literal (IntLiteral (i `rem` j)))))
      _ -> Nothing

  , primStepEntry $(textNameLit 'GHC.Base.divInt) $ \case
      PrimStepContext{..}
        | [ DC intDc [Left (Literal (IntLiteral i))]
          , DC _     [Left (Literal (IntLiteral j))]
          ] <- args
        -> reduce $ catchArithException $ App (Data intDc)
             (Literal (IntLiteral (toInteger (fromInteger i `div` fromInteger j :: Int))))
      _ -> Nothing


  , primStepEntry $(textNameLit 'GHC.Base.modInt) $ \case
      PrimStepContext{..}
        | [ DC intDc [Left (Literal (IntLiteral i))]
          , DC _     [Left (Literal (IntLiteral j))]
          ] <- args
        -> reduce (catchDivByZero (App (Data intDc) (Literal (IntLiteral (i `mod` j)))))
      _ -> Nothing
  ]

-- | The string that @unpackCString#@ or @unpackCStringUtf8#@ makes of a
-- literal with these bytes.
unpackLiteral :: (Addr# -> String) -> String -> String
unpackLiteral unpack bytes = unsafeDupablePerformIO $
  -- 'GHC.CString.unpackCStringUtf8#' reads up to three bytes past the end of
  -- a literal that ends in the middle of a character, so add that many.
  BS.useAsCString (Char8.pack bytes <> BS.replicate 3 0) $ \(Ptr addr) ->
    evaluate (force (unpack addr))
