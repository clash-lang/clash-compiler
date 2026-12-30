-- | 'prefixName' was lost when it was applied to a case-expression with a
-- result that can't be represented in hardware, such as a tuple with a
-- function.
module PrefixNameCaseOfCase where

import qualified Prelude as P
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.FilePath ((</>))

import Clash.Magic (prefixName)
import Clash.Prelude

multiply :: Unsigned 8 -> Unsigned 8 -> Unsigned 8
multiply a b = a * b
{-# OPAQUE multiply #-}

f :: Bool -> Unsigned 8 -> Unsigned 8 -> (Unsigned 8 -> Unsigned 8, Unsigned 8)
f b x y = if b then ((+ 1), multiply x y) else ((+ 2), y)
{-# NOINLINE f #-}

topEntity :: Bool -> Unsigned 8 -> Unsigned 8 -> Unsigned 8
topEntity b x y = case prefixName @"pre" (f b x y) of
  (g, z) -> g z

mainVerilog :: IO ()
mainVerilog = do
  [topDir] <- getArgs
  content <- readFile (topDir </> show 'topEntity </> "topEntity.v")
  if "multiply pre_" `isInfixOf` content
    then pure ()
    else P.error ("Expected an instance name with prefix:\n\n" <> content)
