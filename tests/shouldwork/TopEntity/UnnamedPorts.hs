-- | Clash didn't generate a name for an unnamed port in a 'PortProduct', but only
-- used the prefix or a number. That gave duplicate names, and names that aren't
-- valid in HDL.
module UnnamedPorts where

import Control.Monad (forM_, unless)
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.FilePath ((</>))
import qualified Prelude as P

import Clash.Explicit.Prelude

topEntity ::
  ((Clock System, Reset System), Signal System (Unsigned 8)) ->
  (Clock System, (Unsigned 8, Unsigned 8)) ->
  ((Clock System, Reset System), Signal System (Unsigned 8)) ->
  Signal System (Unsigned 8, Unsigned 8)
topEntity ((clk1, rst1), x) (clk2, (a, b)) ((clk3, rst3), y) =
  bundle
    ( register clk1 rst1 enableGen 0 x
    , delay clk2 enableGen 0 (register clk3 rst3 enableGen 0 (pure (a + b) + y))
    )
{-# OPAQUE topEntity #-}
{-# ANN topEntity
  (Synthesize
    { t_name = "top"
    , t_inputs =
        [ PortProduct "" []
        , PortProduct "p" [PortName "", PortProduct "" [PortName "a", PortName ""]]
        , PortProduct "q" [PortProduct "" [PortName "clk"]]
        ]
    , t_output = PortProduct "res" [PortName "", PortName ""]
    }) #-}

mainVerilog :: IO ()
mainVerilog = do
  [topDir] <- getArgs
  content <- readFile (topDir </> show 'topEntity </> "top.v")
  -- "q_0" must be the signal: a part that isn't in the annotation gets the first
  -- number, before the unnamed reset
  forM_ ["p_0", "p_a", "p_1", "q_clk", "[7:0] q_0", "q_1", "res_0", "res_1"] $ \port ->
    unless (words port `isInfixOf` words content) $
      P.error (P.unlines ["Expected a port called " <> port, "", content])
