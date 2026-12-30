-- Clash used one specialization of 'twice' for functions that differ only in
-- the attributes of their registers, so one of them got the wrong attributes.
module T3651_AnnotateRegSpecialize where

import qualified Prelude as P

import Clash.Annotations.SynthesisAttributes
import Clash.Explicit.Prelude

import Data.List (isPrefixOf, sort, tails)
import System.Directory (listDirectory)
import System.Environment (getArgs)
import System.FilePath ((</>), takeExtension)

twice ::
  (Signal System Bit -> Signal System Bit) ->
  Signal System Bit ->
  Signal System Bit
twice f = f . f
{-# OPAQUE twice #-}

topEntity ::
  Clock System ->
  Signal System Bit ->
  Signal System Bit ->
  Signal System Bit ->
  Signal System (Bit, Bit, Bit)
topEntity clk x y z = bundle (plain, first, second)
 where
  plain = twice (\s -> delay clk enableGen 0 s) x
  first = twice (\s -> annotateReg (Attr "first" :> Nil) (delay clk enableGen 0 s)) y
  second = twice (\s -> annotateReg (Attr "second" :> Nil) (delay clk enableGen 0 s)) z

-- | Number of registers without attributes, with @first@, and with @second@
countRegisters :: String -> (Int, Int, Int)
countRegisters hdl =
  (count " reg " - count "*) reg ", count "(* first *) reg ", count "(* second *) reg ")
 where
  count needle = P.length (P.filter (needle `isPrefixOf`) (tails hdl))

mainVerilog :: IO ()
mainVerilog = do
  [topDir] <- getArgs
  let dir = topDir </> show 'topEntity
  files <- P.filter ((== ".v") . takeExtension) <$> listDirectory dir
  counts <- P.mapM (fmap countRegisters . P.readFile . (dir </>)) files
  let actual = P.filter (/= (0, 0, 0)) (sort counts)
      expected = [(0, 0, 2), (0, 2, 0), (2, 0, 0)]
  if actual == expected
    then pure ()
    else P.error ("Expected: " <> show expected <> ", but got: " <> show actual)
