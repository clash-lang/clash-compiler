{-# LANGUAGE CPP #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- With -fno-local-float-out, Clash inlines 'dup' while it normalizes
-- 'topEntity', so that the applications of 'Just' and 'bar' are let-bindings
-- of one let-expression. Without it, Clash only inlines 'dup' when it flattens
-- the netlist. By then the application of 'bar' is part of the application of
-- 'Just'.
#ifdef NO_LOCAL_FLOAT_OUT
{-# OPTIONS_GHC -fno-local-float-out #-}
#endif

module TXXXX_inlineCleanup_duplication where

import Clash.Prelude
import Clash.Annotations.Primitive (Primitive (InlineYamlPrimitive), HDL (..))

import qualified Prelude as P

import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.FilePath ((</>))

-- | A black box that is rendered as an HDL expression.
bar :: BitVector 8 -> BitVector 8 -> BitVector 8
bar !x !y = x + y
{-# OPAQUE bar #-}
{-# ANN bar (InlineYamlPrimitive [Verilog] $ unlines
  [ "BlackBox:"
  , "  name: " <> show 'bar
  , "  kind: Expression"
  , "  template: \"(~ARG[0] + ~ARG[1]) /* bar-expression */\""
  ]) #-}

dup :: Bool -> a -> (a, a)
dup False _ = (undefined, undefined)
dup True x = (x, x)

-- | The result of 'bar' is used once, by a constructor application that is
-- used twice. The HDL should still apply 'bar' once.
topEntity ::
  BitVector 8 ->
  BitVector 8 ->
  (Maybe (BitVector 8), Maybe (BitVector 8))
topEntity x y = dup True (Just (bar x y))

mainVerilog :: IO ()
mainVerilog = do
  [topDir] <- getArgs
  content <- readFile (topDir </> show 'topEntity </> "topEntity.v")
  let n = P.length (P.filter ("bar-expression" `isInfixOf`) (lines content))
  if n == 1
    then pure ()
    else P.error ("Expected 1 application of bar, got " <> show n <> " in:\n\n" <> content)
