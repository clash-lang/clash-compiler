-- | The Verilog template of 'replace' used its index and value inside a generate
-- loop, which made a copy of their logic for every element of the vector. The
-- vector next to it is unsigned, so a shift of a 'Signed' put in zeros.
module T3629_ReplaceDuplicatedValue where

import Clash.Explicit.Testbench
import Clash.Prelude
import Control.Monad (when)
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.FilePath ((</>))
import qualified Prelude as P

topEntity ::
  (Unsigned 8, Unsigned 8) ->
  (Int, Int) ->
  Unsigned 1 ->
  Signed 8 ->
  (Vec 6 (Unsigned 8), Vec 1 (Signed 8))
topEntity (a, b) (i, j) k s =
  (replace (i * j) (a * b) (repeat 1), replace k (shiftR s 1) (1 :> Nil))
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst
    $  ((3, 4), (0, 3), 0, -3)
    :> ((100, 3), (5, 1), 0, -128)
    :> ((7, 8), (-1, -2), 0, 77)
    :> Nil
  expectedOutput = outputVerifier' clk rst
    $  (12 :> 1 :> 1 :> 1 :> 1 :> 1 :> Nil, (-2) :> Nil)
    :> (1 :> 1 :> 1 :> 1 :> 1 :> 44 :> Nil, (-64) :> Nil)
    :> (1 :> 1 :> 56 :> 1 :> 1 :> 1 :> Nil, 38 :> Nil)
    :> Nil
  done = expectedOutput ((\(ab, ij, k, s) -> topEntity ab ij k s) <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}

mainVerilog :: IO ()
mainVerilog = do
  [topDir] <- getArgs
  content <- P.readFile (topDir </> P.show 'topEntity </> "topEntity.v")
  when (P.any (\l -> "==" `isInfixOf` l && " * " `isInfixOf` l) (P.lines content)) $
    P.error ("Multiplication inside of the loop in:\n\n" <> content)
