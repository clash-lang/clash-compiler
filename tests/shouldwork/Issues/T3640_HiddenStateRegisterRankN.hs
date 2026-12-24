{-# LANGUAGE TemplateHaskellQuotes #-}

-- | The type of the register is a type variable of an argument with a rank-N
-- type. That it isn't known at first shouldn't make Clash build a copy of the
-- register for every use.
module T3640_HiddenStateRegisterRankN where

import Clash.Prelude

import qualified Prelude as P

import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.FilePath ((</>))

applyWidth ::
  (forall n. KnownNat n => Signal dom (Unsigned n) -> Signal dom (Unsigned n)) ->
  Signal dom (Unsigned 8) -> Signal dom (Unsigned 8)
applyWidth f x = f x
{-# OPAQUE applyWidth #-}

topEntity ::
  Clock System -> Reset System -> Enable System ->
  Signal System (Unsigned 8) -> Signal System (Unsigned 8)
topEntity clk rst en i = withClockResetEnable clk rst en $
  applyWidth (mealy (\s x -> (s * x + 3, s + x)) 0) i

mainVerilog :: IO ()
mainVerilog = do
  [topDir] <- getArgs
  content <- readFile (topDir </> show 'topEntity </> "applyWidth.v")
  let n = P.length (P.filter ("always @" `isInfixOf`) (lines content))
  if n == 1
    then pure ()
    else P.error ("Expected 1 register, got " <> show n <> " in:\n\n" <> content)
