{-# LANGUAGE TemplateHaskell #-}

-- | Clash couldn't pass the constructor of a product type with a custom bit
-- representation to a higher-order primitive.
module CustomProductConstructor where

import Clash.Annotations.BitRepresentation
import Clash.Annotations.BitRepresentation.Deriving (deriveBitPack)
import Clash.Explicit.Testbench
import Clash.Prelude

data P = P (Unsigned 4) Bool

{-# ANN module (DataReprAnn $(liftQ [t|P|]) 5
      [ConstrRepr 'P 0 0 [0b01111, 0b10000]]) #-}
deriveBitPack [t|P|]

topEntity :: Vec 2 (Unsigned 4) -> Vec 2 Bool -> Vec 2 (BitVector 5)
topEntity xs ys = map pack (zipWith P xs ys)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst ((5 :> 6 :> Nil, True :> False :> Nil) :> Nil)
  expectedOutput = outputVerifier' clk rst ((0b10101 :> 0b00110 :> Nil) :> Nil)
  done = expectedOutput (uncurry topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
