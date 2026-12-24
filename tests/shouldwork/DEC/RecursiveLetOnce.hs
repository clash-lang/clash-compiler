-- | Clash merged the calls of @f@ and those of @g@, and gave both of them their
-- own copy of the recursive @ys@.
module RecursiveLetOnce where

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

mac :: Unsigned 8 -> Unsigned 8 -> Unsigned 8
mac x y = x * y + 3
{-# OPAQUE mac #-}

topEntity :: Bool -> Vec 4 (Unsigned 8) -> (Unsigned 8, Unsigned 8)
topEntity b xs = case b of
  True -> (f (last ys), g (head ys))
  False -> (f (head xs), g (last xs))
 where
  ys = zipWith mac xs (1 :> init ys)

mainVerilog :: IO ()
mainVerilog = do
  [topDir] <- getArgs
  content <- readFile (topDir </> show 'topEntity </> "topEntity.v")
  let count name = P.length (P.filter (("  " <> name <> " ") `isInfixOf`) (lines content))
  when ((count "f", count "g", count "mac") /= (1, 1, 1)) $
    P.error ("Expected one 'f', 'g' and 'mac' in:\n" <> content)
