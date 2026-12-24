-- | Clash took the recursive call for one with the same argument, because @a@
-- and @b@ are the fields of that argument. But they are the fields of @Neg@.
module T3648_RecursionOtherConstructor where

import Clash.Prelude

data E = Pos (Unsigned 8, Unsigned 8) | Neg (Unsigned 8, Unsigned 8) | Zero
  deriving (Generic, BitPack)

val :: E -> Signed 9
val (Pos (a, b)) = bitCoerce (add a b)
val (Neg (a, b)) = negate (val (Pos (a, b)))
val Zero         = 0
-- Otherwise Clash inlines @val@ after normalization, which unrolls the recursion.
{-# OPAQUE val #-}

topEntity :: E -> Signed 9
topEntity = val
