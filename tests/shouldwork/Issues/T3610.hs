{-# LANGUAGE TemplateHaskellQuotes #-}

module T3610 where

import Clash.Prelude

import qualified Prelude as P

import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.FilePath ((</>))

g :: BitVector 8 -> BitVector 8 -> BitVector 8
g a b = a * b + a
{-# OPAQUE g #-}

h :: (BitVector 8, BitVector 8) -> BitVector 8 -> BitVector 8
h (a, b) c = (a `xor` c) + b
{-# OPAQUE h #-}

-- | The arguments of 'g' and 'h' do not depend on the elements of the vectors,
-- so they should be computed once, outside of the generate loops.
topEntity ::
  BitVector 8 ->
  BitVector 8 ->
  Vec 4 (BitVector 8) ->
  (Vec 4 (BitVector 8), Vec 4 (BitVector 8))
topEntity x y v = (map (g (x * y)) v, map (h (x - y, y)) v)
{-# OPAQUE topEntity #-}

-- | Remove all lines that are part of a generate block
dropGenerate :: [String] -> [String]
dropGenerate ls = case P.break ("generate" `isInfixOf`) ls of
  (pre, _ : rest) ->
    pre <> dropGenerate (P.drop 1 (P.dropWhile (not . isInfixOf "endgenerate") rest))
  (pre, []) -> pre

mainVerilog :: IO ()
mainVerilog = do
  [topDir] <- getArgs
  content <- readFile (topDir </> show 'topEntity </> "topEntity.v")
  let
    count needle = P.length . P.filter (needle `isInfixOf`)
    check needle
      | count needle (lines content) == 1
      , count needle (dropGenerate (lines content)) == 1
      = pure ()
      | otherwise
      = P.error ("Expected '" <> needle <> "' once, outside of a generate block, in:\n\n" <> content)
  check "x * y"
  check "x - y"
