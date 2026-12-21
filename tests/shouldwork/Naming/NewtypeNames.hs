{-# LANGUAGE TemplateHaskellQuotes #-}
-- | Components that return a newtype, or take a newtype of a product of
-- clocks, keep the port names the user gave them.
module NewtypeNames where

import qualified Prelude as P
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.FilePath ((</>))

import Clash.Explicit.Prelude

newtype Meters = Meters (Unsigned 8)
  deriving (Generic, NFDataX)

newtype Control dom = Control (Clock dom, Reset dom, Enable dom)

scale :: Unsigned 8 -> Unsigned 8 -> Meters
scale factor offset = Meters (factor * 3 + offset)
{-# OPAQUE scale #-}

hold ::
  KnownDomain dom => Control dom -> Signal dom Meters -> Signal dom Meters
hold (Control (clk, rst, en)) = register clk rst en (Meters 0)
{-# OPAQUE hold #-}

topEntity ::
  Clock System -> Reset System -> Enable System ->
  Signal System (Unsigned 8) -> Signal System (Unsigned 8) ->
  Signal System Meters
topEntity clk rst en a b =
  hold (Control (clk, rst, en)) (scale <$> a <*> b)
{-# OPAQUE topEntity #-}

assertIn :: String -> String -> IO ()
assertIn needle haystack
  | needle `isInfixOf` haystack = return ()
  | otherwise = P.error $ P.concat
      [ "Expected:\n\n  ", needle, "\n\nIn:\n\n", haystack ]

assertNotIn :: String -> String -> IO ()
assertNotIn needle haystack
  | needle `isInfixOf` haystack = P.error $ P.concat
      [ "Did not expect:\n\n  ", needle, "\n\nIn:\n\n", haystack ]
  | otherwise = return ()

readHdl :: FilePath -> IO String
readHdl file = do
  [topDir] <- getArgs
  readFile (topDir </> show 'topEntity </> file)

mainVerilog :: IO ()
mainVerilog = do
  scaleHdl <- readHdl "scale.v"
  assertIn "input wire [7:0] factor" scaleHdl
  assertIn "input wire [7:0] offset" scaleHdl
  holdHdl <- readHdl "hold.v"
  -- The clock is a port by itself, not a slice of a packed product
  assertNotIn "_projection" holdHdl

mainSystemVerilog :: IO ()
mainSystemVerilog = do
  scaleHdl <- readHdl "scale.sv"
  assertIn "input wire logic [7:0] factor" scaleHdl
  assertIn "input wire logic [7:0] offset" scaleHdl
  holdHdl <- readHdl "hold.sv"
  assertNotIn "_projection" holdHdl

mainVHDL :: IO ()
mainVHDL = do
  scaleHdl <- readHdl "scale.vhdl"
  assertIn "factor : in unsigned(7 downto 0)" scaleHdl
  assertIn "offset : in unsigned(7 downto 0)" scaleHdl
  holdHdl <- readHdl "hold.vhdl"
  assertNotIn "_projection" holdHdl
