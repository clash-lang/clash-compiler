-- | Clash merged the two calls of @map@, and put a copy of the case subject,
-- with an instance of @h@, in the function that it builds for every element.
module SubjectOutsideMap where

import qualified Prelude as P

import Control.Monad (when)
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.FilePath ((</>))

import Clash.Prelude

f :: Unsigned 8 -> Unsigned 8
f x = x + 1
{-# OPAQUE f #-}

g :: Unsigned 8 -> Unsigned 8
g x = x + 2
{-# OPAQUE g #-}

h :: Unsigned 8 -> Unsigned 8
h x = x * x
{-# OPAQUE h #-}

topEntity :: Unsigned 8 -> Vec 6 (Unsigned 8) -> Vec 6 (Unsigned 8)
topEntity a xs = case h a > 20 of
  True -> map f xs
  False -> map g xs

mainVerilog :: IO ()
mainVerilog = do
  [topDir] <- getArgs
  content <- readFile (topDir </> show 'topEntity </> "topEntity.v")
  let
    loop = P.takeWhile (/= "  endgenerate") $
      P.dropWhile (/= "  generate") (lines content)
  when (null loop || P.any ("  h h_" `isInfixOf`) loop) $
    P.error ("Expected a generate loop without an instance of 'h' in:\n" <> content)
