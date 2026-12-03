module InlineCleanupChain where

import Clash.Explicit.Prelude

type Counters = (Signal System (Unsigned 8), Signal System (Unsigned 8))

counters :: Clock System -> Counters
counters clk = (c1, c2)
 where
  c1 = delay clk enableGen 0 (c1 + 1)
  c2 = delay clk enableGen 0 (c2 + 2)
{-# OPAQUE counters #-}

-- | Takes the pair of the previous step apart with a lazy pattern and builds
-- a new one.
swap :: () -> (Clock System -> Counters) -> Clock System -> Counters
swap _ f clk = (b, a)
 where
  (a, b) = f clk

-- | Compile time should be linear in the number of steps. With 32 steps,
-- exponential time means this does not finish.
topEntity :: Clock System -> Counters
topEntity = foldr swap counters (repeat () :: Vec 32 ())
