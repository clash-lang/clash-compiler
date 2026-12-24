{-# LANGUAGE TemplateHaskellQuotes #-}

-- | The type of the registers is hidden in an existential, and the registers
-- depend on each other. That the type isn't known at first shouldn't make Clash
-- build a copy of a register for every use.
module T3640_HiddenStateRegisterChain where

import Clash.Prelude

import qualified Prelude as P

import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.FilePath ((</>))

data Some = forall a. (Num a, NFDataX a) => Some a (Unsigned 8 -> a) (a -> Unsigned 8)

hidden :: Unsigned 8 -> Some
hidden n = Some n (+ 1) (* n)
{-# OPAQUE hidden #-}

topEntity ::
  Clock System -> Reset System -> Enable System ->
  Signal System (Unsigned 8) -> Signal System (Unsigned 8)
topEntity clk rst en i = withClockResetEnable clk rst en $
  case hidden 5 of
    Some a0 to from ->
      let x = to <$> i
          r0 = register a0 (r0 + r1 + r2 + x)
          r1 = register a0 (r1 + r2 + r0 + x)
          r2 = register a0 (r2 + r0 + r1 + x)
      in  from <$> (r0 + r1 + r2)

mainVerilog :: IO ()
mainVerilog = do
  [topDir] <- getArgs
  content <- readFile (topDir </> show 'topEntity </> "topEntity.v")
  let n = P.length (P.filter ("always @" `isInfixOf`) (lines content))
  if n == 3
    then pure ()
    else P.error ("Expected 3 registers, got " <> show n <> " in:\n\n" <> content)
