-- | Clash named the field of a record after the record while the record still was
-- a template hole. That gave invalid VHDL ('escaped'), and a signal with the
-- name of another signal in Verilog ('shadowed').
module T3655_RecordFieldInFunctionArgument where

import Clash.Prelude
import Clash.Explicit.Testbench

data Config = Config { offset :: Unsigned 4, mode :: Maybe (Unsigned 4) }
  deriving (Generic, NFDataX)

escaped :: Vec 2 Config -> Vec 2 (Unsigned 4)
escaped = map (\c -> maybe 0 (+ offset c) (mode c)) . reverse
{-# OPAQUE escaped #-}

shadowed :: Unsigned 4 -> Vec 2 Config -> Vec 2 (Unsigned 4)
shadowed map_in_mode = map select
 where
  select c = case mode c of
    Nothing -> map_in_mode
    Just 0  -> 1
    Just _  -> 2
{-# OPAQUE shadowed #-}

topEntity :: Unsigned 4 -> Vec 2 Config -> (Vec 2 (Unsigned 4), Vec 2 (Unsigned 4))
topEntity k cs = (escaped cs, shadowed k cs)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst
    (  (7, Config 1 (Just 2) :> Config 3 Nothing :> Nil)
    :> (9, Config 4 Nothing :> Config 5 (Just 0) :> Nil)
    :> Nil )
  expectedOutput = outputVerifier' clk rst
    (  (0 :> 3 :> Nil, 2 :> 7 :> Nil)
    :> (5 :> 0 :> Nil, 9 :> 1 :> Nil)
    :> Nil )
  done = expectedOutput (uncurry topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
