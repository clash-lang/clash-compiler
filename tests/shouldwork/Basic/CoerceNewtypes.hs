{-# LANGUAGE DerivingVia #-}
-- | 'coerce' between a type and newtypes of it, also under 'Vec', tuples and
-- 'Signal', and a class instance derived via a newtype.
module CoerceNewtypes where

import Clash.Explicit.Prelude
import Clash.Explicit.Testbench
import Data.Coerce (coerce)

newtype Age = Age (Unsigned 8)
  deriving newtype (Eq, Ord, Num, NFDataX, ShowX)

class Scale a where
  scale :: a -> a

newtype Doubled a = Doubled a

instance Num a => Scale (Doubled a) where
  scale (Doubled a) = Doubled (a + a)

newtype Height = Height (Unsigned 8)
  deriving Scale via (Doubled (Unsigned 8))

sumAges :: Vec 3 Age -> Age
sumAges = sum
{-# OPAQUE sumAges #-}

topEntity ::
  Clock System ->
  Reset System ->
  Signal System (Vec 3 (Unsigned 8), Unsigned 8) ->
  Signal System (Unsigned 8, Unsigned 8, Bool)
topEntity clk rst xs = bundle (coerce total, coerce scaled, older)
 where
  (ages, h) = unbundle (coerce xs :: Signal System (Vec 3 Age, Height))
  total = register clk rst enableGen (Age 3) (fmap sumAges ages)
  scaled = fmap scale h
  older = liftA2 (>) (fmap head ages) total
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst
    ( (1 :> 2 :> 3 :> Nil, 5)
   :> (9 :> 0 :> 1 :> Nil, 100)
   :> (2 :> 2 :> 2 :> Nil, 200)
   :> Nil)
  expectedOutput = outputVerifier' clk rst
    ( (3, 10, False)
   :> (6, 200, True)
   :> (10, 144, False)
   :> Nil)
  done = expectedOutput (topEntity clk rst testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
