{-# OPTIONS_GHC -funfolding-use-threshold=0 #-}

-- | A constructor field or function argument such as @foldr xor low v@ was
-- copied to every use, because @xor@ counted as a constant. So each @map@ built
-- the @foldr@ for every element.
module T3638_PrimitiveAsArgument where

import qualified Prelude as P
import Control.Monad (when)
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.FilePath ((</>))

import Clash.Explicit.Testbench
import Clash.Prelude

data D = D Bit (Bit -> Bit)

-- | Clash, not GHC, takes this constructor apart
field :: Vec 8 Bit -> D
field v = D (foldr xor low v) complement
{-# OPAQUE field #-}

-- | Clash, not GHC, inlines this function
argument :: Bit -> Vec 4 Bit -> Vec 4 Bit
argument p = map (.|. p)

topEntity :: Vec 8 Bit -> Vec 8 Bit -> Vec 4 Bit -> (Bit, Vec 4 Bit, Vec 4 Bit)
topEntity v w xs = case field v of
  D q g -> (g q, map (.&. q) xs, argument (foldr xor low w) xs)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst
    (  (0b10110000, 0b00000001, 0b1010)
    :> (0b11000000, 0b11000000, 0b0110)
    :> (0b11111110, 0b11100000, 0b0110)
    :> Nil )
  expectedOutput = outputVerifier' clk rst
    (  (0, bv2v 0b1010, bv2v 0b1111)
    :> (1, bv2v 0b0000, bv2v 0b0110)
    :> (0, bv2v 0b0110, bv2v 0b1111)
    :> Nil )
  done = expectedOutput (top <$> testInput)
  top (v, w, xs) = topEntity (bv2v v) (bv2v w) (bv2v xs)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen

-- | Lines inside instances of @map@
mapBlocks :: [String] -> [String]
mapBlocks ls = case P.dropWhile (not . ("// map begin" `isInfixOf`)) ls of
  [] -> []
  ls1 -> let (block, rest) = P.break ("// map end" `isInfixOf`) ls1
         in block <> mapBlocks rest

mainVerilog :: IO ()
mainVerilog = do
  [topDir] <- getArgs
  content <- readFile (topDir </> show 'topEntity </> "topEntity.v")
  -- One 'foldr' for 'v' and one for 'w', outside the 'map's
  let folds = P.length . P.filter ("// foldr start" `isInfixOf`)
  when (folds (mapBlocks (lines content)) /= 0
        || folds (lines content) /= 2) $
    P.error ("Expected two folds outside maps in:\n\n" <> content)
