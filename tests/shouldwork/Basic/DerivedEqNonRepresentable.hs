-- | GHC derives '==' by comparing constructor tags. Clash didn't look through
-- the primitive for that, so it couldn't remove a type with a 'String' field
-- from the design.
module DerivedEqNonRepresentable where

import Clash.Explicit.Testbench
import Clash.Prelude

data Status = Ok | Busy | Failed String
  deriving Eq

status :: Unsigned 8 -> Status
status 0 = Ok
status 1 = Busy
status 2 = Failed "timeout"
status _ = Failed "unknown"

topEntity :: Unsigned 8 -> Unsigned 8 -> (Bool, Bool, Bool)
topEntity x y =
  (status x == Busy, status x /= Failed "timeout", status x == status y)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst
    ((0, 1) :> (1, 1) :> (2, 2) :> (2, 3) :> (3, 4) :> Nil)
  expectedOutput = outputVerifier' clk rst
    (  (False, True, False)
    :> (True, True, True)
    :> (False, False, True)
    :> (False, False, False)
    :> (False, True, True)
    :> Nil )
  done = expectedOutput (uncurry topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
