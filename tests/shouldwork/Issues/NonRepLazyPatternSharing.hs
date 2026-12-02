{-# LANGUAGE TemplateHaskellQuotes #-}

module NonRepLazyPatternSharing where

import Clash.Prelude

import qualified Prelude as P

import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.FilePath ((</>))

-- | A recursive, and therefore non-representable, type
data Tree = Leaf | Node String String Tree

counter ::
  HiddenClockResetEnable System =>
  () ->
  (SimOnly Tree, Signal System (Unsigned 8), Signal System (Unsigned 8))
counter () = (SimOnly Leaf, cnt, cnt)
 where
  cnt = register 0 (cnt + 1)

-- | GHC desugars the lazy pattern to a non-representable binder
--
-- > t_a_b :: (Tree, a, b)
-- > t_a_b = case f i of (ds, a, b) -> case ds of SimOnly t -> (t, a, b)
--
-- which is used three times. Clash lifts it to a global function, and
-- 'inlineNonRep' inlines that function at every use. When 'named' is
-- specialized on 'counter', the body of 'counter' is part of that function, so
-- the counter used to be duplicated.
named :: (i -> (SimOnly Tree, a, b)) -> i -> (SimOnly Tree, a, b)
named f i = (SimOnly (Node "file" "name" t), a, b)
 where
  (SimOnly t, a, b) = f i

topEntity ::
  Clock System ->
  Reset System ->
  Enable System ->
  (Signal System (Unsigned 8), Signal System (Unsigned 8))
topEntity clk rst ena = (a, b)
 where
  (_, a, b) = withClockResetEnable clk rst ena (named counter ())

mainVerilog :: IO ()
mainVerilog = do
  [topDir] <- getArgs
  content <- readFile (topDir </> show 'topEntity </> "topEntity.v")
  let n = P.length (P.filter ("always @(posedge" `isInfixOf`) (lines content))
  if n == 1
    then pure ()
    else P.error ("Expected 1 register, got " <> show n <> " in:\n\n" <> content)
