-- | Clash couldn't match on, or create, a value of a data type that is itself
-- annotated with a synthesis attribute.
module T3652_AnnotatedDataType where

import Clash.Annotations.SynthesisAttributes
import Clash.Explicit.Prelude
import Clash.Explicit.Testbench

type Keep = 'BoolAttr "keep" 'True

data R = R { a :: Maybe (Unsigned 8) `Annotate` Keep, b :: Bool }
  deriving (Generic, NFDataX, BitPack)

topEntity ::
  R ->
  Maybe (Unsigned 8) `Annotate` Keep ->
  (Maybe (Unsigned 8) `Annotate` Keep, BitVector 10)
topEntity r m = (result, pack r)
 where
  result = case m of
    Just x -> Just (x + 1)
    Nothing | b r -> a r
    Nothing -> Just 7
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst
    (  (R (Just 1) True, Just 2)
    :> (R (Just 1) True, Nothing)
    :> (R (Just 3) False, Nothing)
    :> Nil )
  expectedOutput = outputVerifier' clk rst
    (  (Just 3, 0b1_00000001_1)
    :> (Just 1, 0b1_00000001_1)
    :> (Just 7, 0b1_00000011_0)
    :> Nil )
  done = expectedOutput (uncurry topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
