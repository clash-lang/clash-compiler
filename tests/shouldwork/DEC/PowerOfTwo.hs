-- | Clash shared the divisions of the alternatives, which turned four shifts
-- into a divider that divides by a variable.
module PowerOfTwo where

import qualified Prelude as P

import Control.Monad (when)
import Data.List (isPrefixOf, tails)
import System.Environment (getArgs)
import System.FilePath ((</>))

import Clash.Prelude

topEntity :: BitVector 2 -> Unsigned 32 -> Unsigned 32
topEntity s x = case s of
  0 -> x `div` 2
  1 -> x `div` 4
  2 -> x `div` 8
  _ -> x `div` 16
{-# OPAQUE topEntity #-}

-- | Every alternative has its own division by a constant
mainVerilog :: IO ()
mainVerilog = do
  [topDir] <- getArgs
  content <- readFile (topDir </> show 'topEntity </> "topEntity.v")
  let divisions = P.filter (" / " `isPrefixOf`) (tails content)
  when (P.length divisions /= 4) $
    P.error ("Expected four divisions in:\n" <> content)
