{-# LANGUAGE TemplateHaskellQuotes #-}

-- | The type of the register is hidden in an existential. That it isn't known at
-- first shouldn't make Clash build a copy of the register for every use.
module T3640_HiddenStateRegister where

import Clash.Prelude

import qualified Prelude as P

import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.FilePath ((</>))

data Machine i o = forall s. NFDataX s => Machine (s -> i -> (s, o)) s

acc :: Unsigned 8 -> Machine (Unsigned 8) (Unsigned 8)
acc n = Machine (\s i -> (s * i + n, s + i)) 0
{-# OPAQUE acc #-}

topEntity ::
  Clock System -> Reset System -> Enable System ->
  Signal System (Unsigned 8) -> Signal System (Unsigned 8)
topEntity clk rst en i = withClockResetEnable clk rst en $
  case acc 3 of
    Machine f s -> mealy f s i

mainVerilog :: IO ()
mainVerilog = do
  [topDir] <- getArgs
  content <- readFile (topDir </> show 'topEntity </> "topEntity.v")
  let n = P.length (P.filter ("always @" `isInfixOf`) (lines content))
  if n == 1
    then pure ()
    else P.error ("Expected 1 register, got " <> show n <> " in:\n\n" <> content)
