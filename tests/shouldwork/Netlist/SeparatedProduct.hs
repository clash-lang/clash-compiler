-- | A product with a clock is split up when it's given to a function. If it's used
-- more than once, a product of only variables shouldn't stay behind in the HDL, and
-- the multiplier in the other product shouldn't be duplicated.
module SeparatedProduct where

import Control.Monad (unless)
import Data.List (isPrefixOf, tails)
import System.Environment (getArgs)
import System.FilePath ((</>))
import qualified Prelude as P

import Clash.Explicit.Prelude

type ClockAndSignal = (Clock System, Signal System (Unsigned 8))

f :: ClockAndSignal -> Signal System (Unsigned 8)
f (clk, x) = delay clk enableGen 3 x
{-# OPAQUE f #-}

g :: ClockAndSignal -> Signal System (Unsigned 8)
g (clk, x) = delay clk enableGen 4 (x + 1)
{-# OPAQUE g #-}

pair :: Clock System -> Signal System (Unsigned 8) -> ClockAndSignal
pair clk x = (clk, x)

timesThree :: Clock System -> Signal System (Unsigned 8) -> ClockAndSignal
timesThree clk x = (clk, x * 3)

topEntity ::
  Clock System ->
  Signal System (Unsigned 8) ->
  Signal System (Unsigned 8) ->
  Signal System (Unsigned 8)
topEntity clk x y = f p + g p + f q + g q
 where
  p = pair clk x
  q = timesThree clk y
{-# OPAQUE topEntity #-}

assertCount :: String -> Int -> String -> IO ()
assertCount needle expected haystack =
  unless (actual == expected) $
    P.error (P.unlines ["Expected " <> show expected <> " times: " <> needle, "", haystack])
 where
  actual = P.length (P.filter (needle `isPrefixOf`) (tails haystack))

mainVerilog :: IO ()
mainVerilog = do
  [topDir] <- getArgs
  content <- readFile (topDir </> show 'topEntity </> "topEntity.v")
  assertCount "* 8'd3" 1 content
  assertCount "{clk," 1 content
