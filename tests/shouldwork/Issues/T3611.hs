-- | Every product is used once, so it should end up in the HDL once, even if
-- the template of the primitive that uses it renders that argument repeatedly.
module T3611 where

import Clash.Prelude

import Control.Monad (when)
import Data.List (isPrefixOf, tails)
import System.Environment (getArgs)
import System.FilePath ((</>))
import qualified Prelude as P

topEntity ::
  BitVector 8 ->
  BitVector 8 ->
  Signed 8 ->
  Signed 8 ->
  Int ->
  (BitVector 8, Signed 8, Signed 8, Vec 3 (Signed 8))
topEntity x y a b n =
  ( rotateL (x * y) n
  , rotateR (a * b) n
  , abs (a * (b + 1))
  , iterateI (+ 1) ((a + 1) * b)
  )
{-# OPAQUE topEntity #-}

assertProducts :: FilePath -> IO ()
assertProducts fileName = do
  [topDir] <- getArgs
  content <- readFile (topDir </> show 'topEntity </> fileName)
  let n = P.length (P.filter (" * " `isPrefixOf`) (tails content))
  when (n /= 4) $
    P.error ("Expected 4 multiplications, found " <> show n <> " in:\n\n" <> content)

mainVHDL :: IO ()
mainVHDL = assertProducts "topEntity.vhdl"

mainVerilog :: IO ()
mainVerilog = assertProducts "topEntity.v"

mainSystemVerilog :: IO ()
mainSystemVerilog = assertProducts "topEntity.sv"
