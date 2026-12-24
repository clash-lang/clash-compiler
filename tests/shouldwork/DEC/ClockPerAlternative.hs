-- | Clash merged calls of the same function in different alternatives, also if
-- they run on different clocks. It then selected the clock with a multiplexer.
module ClockPerAlternative where

import qualified Prelude as P

import Control.Monad (forM_, when)
import Data.List (isInfixOf)
import System.Environment (getArgs)
import System.FilePath ((</>))

import Clash.Prelude

accumulate ::
  Clock System ->
  Reset System ->
  Enable System ->
  Signal System (Unsigned 8) ->
  Signal System (Unsigned 8)
accumulate clk rst ena x = withClockResetEnable clk rst ena $
  let acc = register 0 (acc + x) in acc
{-# OPAQUE accumulate #-}

accumulateHidden ::
  HiddenClockResetEnable System =>
  Signal System (Unsigned 8) ->
  Signal System (Unsigned 8)
accumulateHidden x = acc where acc = register 0 (acc + x)
{-# OPAQUE accumulateHidden #-}

-- | The clock is in a tuple in a tuple
accumulateNested ::
  (Signal System (Unsigned 8), (Clock System, Reset System)) ->
  Signal System (Unsigned 8)
accumulateNested (x, (clk, rst)) = accumulate clk rst enableGen x
{-# OPAQUE accumulateNested #-}

topEntity ::
  Clock System ->
  Clock System ->
  Reset System ->
  Reset System ->
  Enable System ->
  Bool ->
  Signal System (Unsigned 8) ->
  Signal System (Unsigned 8, Unsigned 8, Unsigned 8, Unsigned 8)
topEntity clkA clkB rstA rstB ena b x = bundle
  ( if b then accumulate clkA rstA ena x else accumulate clkB rstA ena x
  , if b then accumulate clkA rstA ena x else accumulate clkA rstB ena x
  , if b
      then withClockResetEnable clkA rstA ena accumulateHidden x
      else withClockResetEnable clkB rstA ena accumulateHidden x
  , if b
      then accumulateNested (x, (clkA, rstA))
      else accumulateNested (x, (clkB, rstB))
  )

mainVerilog :: IO ()
mainVerilog = do
  [topDir] <- getArgs
  content <- readFile (topDir </> show 'topEntity </> "topEntity.v")
  forM_ (lines content) $ \line ->
    when ("?" `isInfixOf` line && P.any (`isInfixOf` line) ["clkA", "clkB", "rstA", "rstB"]) $
      P.error ("Multiplexer on a clock or reset:\n" <> content)
