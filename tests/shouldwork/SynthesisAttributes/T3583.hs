module T3583 where

import qualified Prelude as P

import Clash.Prelude

import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.FilePath ((</>))

import T3583a

topEntity ::
  Clock System -> Enable System ->
  Signal System (Unsigned 8) -> Signal System (Unsigned 8)
topEntity clk en =
  withClock clk (withEnable en (markDebug . setName @"my_reg" (keepReg 0)))

assertIn :: String -> String -> IO ()
assertIn needle haystack
  | needle `isInfixOf` haystack = return ()
  | otherwise                   = P.error $ P.concat [ "Expected:\n\n  ", needle
                                                     , "\n\nIn:\n\n", haystack ]

mainVHDL :: IO ()
mainVHDL = do
  [topDir] <- getArgs
  content <- P.readFile (topDir </> show 'topEntity </> "topEntity.vhdl")

  assertIn "attribute keep of my_reg : signal is true;" content
  assertIn "attribute mark_debug of" content

mainVerilog :: IO ()
mainVerilog = do
  [topDir] <- getArgs
  content <- P.readFile (topDir </> show 'topEntity </> "topEntity.v")

  assertIn "(* keep = 1 *) reg [7:0] my_reg" content
  assertIn "(* mark_debug = \"true\" *)" content

mainSystemVerilog :: IO ()
mainSystemVerilog = do
  [topDir] <- getArgs
  content <- P.readFile (topDir </> show 'topEntity </> "topEntity.sv")

  assertIn "(* keep = 1 *) logic [7:0] my_reg" content
  assertIn "(* mark_debug = \"true\" *)" content
