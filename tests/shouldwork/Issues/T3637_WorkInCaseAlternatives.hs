{-# OPTIONS_GHC -funfolding-use-threshold=0 #-}

-- | A constructor field or function argument that is an @if@ with a
-- multiplication in one of its branches was copied to every use, so each @map@
-- built a multiplier for every element.
module T3637_WorkInCaseAlternatives where

import qualified Prelude as P
import Control.Monad (when)
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.FilePath ((</>))

import Clash.Explicit.Testbench
import Clash.Prelude

data D = D (Unsigned 8) (Unsigned 8 -> Unsigned 8)

-- | Clash, not GHC, takes this constructor apart
field :: Bool -> Unsigned 8 -> Unsigned 8 -> D
field b x y = D (if b then x * y else x) (+ 1)
{-# OPAQUE field #-}

-- | Clash, not GHC, inlines this function
argument :: Unsigned 8 -> Vec 4 (Unsigned 8) -> Vec 4 (Unsigned 8)
argument v = map (\x -> (x + v) `xor` v)

topEntity ::
  Bool -> Unsigned 8 -> Unsigned 8 -> Vec 4 (Unsigned 8) ->
  (Unsigned 8, Vec 4 (Unsigned 8), Vec 4 (Unsigned 8))
topEntity b x y v = case field b x y of
  D q g -> (g q, map (+ q) v, argument (if b then y * y else y) v)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst
    (  (True, 3, 5, 1 :> 2 :> 3 :> 4 :> Nil)
    :> (False, 3, 5, 1 :> 2 :> 3 :> 4 :> Nil)
    :> (True, 20, 13, 0 :> 100 :> 200 :> 255 :> Nil)
    :> Nil )
  expectedOutput = outputVerifier' clk rst
    (  (16, 16 :> 17 :> 18 :> 19 :> Nil, 3 :> 2 :> 5 :> 4 :> Nil)
    :> (4, 4 :> 5 :> 6 :> 7 :> Nil, 3 :> 2 :> 13 :> 12 :> Nil)
    :> (5, 4 :> 104 :> 204 :> 3 :> Nil, 0 :> 164 :> 216 :> 1 :> Nil)
    :> Nil )
  done = expectedOutput ((\(b, x, y, v) -> topEntity b x y v) <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen

-- | Lines inside generate blocks
generateBlocks :: [String] -> [String]
generateBlocks ls = case P.dropWhile (/= "  generate") ls of
  [] -> []
  ls1 -> let (block, rest) = P.break (== "  endgenerate") ls1
         in block <> generateBlocks rest

mainVerilog :: IO ()
mainVerilog = do
  [topDir] <- getArgs
  content <- readFile (topDir </> show 'topEntity </> "topEntity.v")
  -- One multiplier for 'x * y' and one for 'y * y', outside the 'map's
  let multipliers = P.length . P.filter (" * " `isInfixOf`)
  when (multipliers (generateBlocks (lines content)) /= 0
        || multipliers (lines content) /= 2) $
    P.error ("Expected two multipliers outside generate blocks in:\n\n" <> content)
