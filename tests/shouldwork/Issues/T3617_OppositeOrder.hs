-- | Clash shared both functions of @topEntity@ between the alternatives, which
-- gave a combinational loop: @f@ took the result of @g@, and @g@ that of @f@.
module T3617_OppositeOrder where

import qualified Prelude as P

import Control.Monad (when)
import Data.List (isPrefixOf)
import System.Environment (getArgs)
import System.FilePath ((</>))

import Clash.Prelude

f :: Unsigned 8 -> Unsigned 8
f x = x * x + 1
{-# OPAQUE f #-}

g :: Unsigned 8 -> Unsigned 8
g x = x * x + 7
{-# OPAQUE g #-}

topEntity :: Bool -> Unsigned 8 -> Unsigned 8 -> Unsigned 8
topEntity b x y = case b of
  True -> f (g x)
  False -> g (f y)
{-# OPAQUE topEntity #-}

-- | One of the functions can still be shared
mainVerilog :: IO ()
mainVerilog = do
  [topDir] <- getArgs
  content <- readFile (topDir </> show 'topEntity </> "topEntity.v")
  let instances = P.filter (\line -> "  f f" `isPrefixOf` line || "  g g" `isPrefixOf` line) (lines content)
  when (P.length instances /= 3) $
    P.error ("Expected three instances in:\n" <> content)
