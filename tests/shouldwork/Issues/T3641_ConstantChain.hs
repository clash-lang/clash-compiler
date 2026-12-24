-- | Every constant uses the previous one more than once. Clash shouldn't
-- evaluate the previous constants again for each of these uses, as that takes
-- exponential time.
module T3641_ConstantChain where

import Clash.Prelude

topEntity :: Index 32 -> (Unsigned 16, BitVector 16, (Unsigned 16, Unsigned 16))
topEntity i = (asyncRom plain i, asyncRom sliced i, asyncRom nested i)
 where
  plain :: Vec 32 (Unsigned 16)
  plain = iterateI (\x -> x * x + 1) 1

  sliced :: Vec 32 (BitVector 16)
  sliced = iterateI (\b -> slice d23 d8 (b ++# b)) 0x1234

  nested :: Vec 32 (Unsigned 16, Unsigned 16)
  nested = iterateI (\(a, b) -> (a * b + a, a * b + 3)) (1, 2)
