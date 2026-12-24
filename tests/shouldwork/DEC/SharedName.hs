-- | Clash shares the instances of @f@ between the alternatives of a case
-- expression, and dropped the names that the user gave to them.
module SharedName where

import qualified Prelude as P

import Control.Monad (forM_, unless)
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.FilePath ((</>))

import Clash.Prelude

f :: Unsigned 8 -> Unsigned 8
f x = x * 3
{-# OPAQUE f #-}

topEntity ::
  Bool -> Unsigned 8 -> Unsigned 8 -> (Unsigned 8, Unsigned 8, Unsigned 8)
topEntity b x y =
  ( prefixName @"outside" (if b then f x else f y)
  , if b then setName @"inside" f x else setName @"inside" f y
  , prefixName @"common" $
      if b then suffixName @"one" f x else suffixName @"other" f y
  )

mainVerilog :: IO ()
mainVerilog = do
  [topDir] <- getArgs
  content <- readFile (topDir </> show 'topEntity </> "topEntity.v")
  forM_ ["f outside_f_", "f inside\n", "f common_f_"] $ \instanceName ->
    unless (instanceName `isInfixOf` content) $
      P.error ("Expected '" <> instanceName <> "' in:\n" <> content)
