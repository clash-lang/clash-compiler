-- | A large constant is the result of a function with a constant argument.
-- Evaluating a part of it shouldn't violate the invariants of normalization,
-- which the testsuite checks.
module LargeConstantArgument where

import Clash.Prelude

type T = (Unsigned 9, Signed 11, Unsigned 16, Signed 24)
type LargeT = (T, T, T, T, T, T)

hold :: a -> a
hold x = x
{-# OPAQUE hold #-}

constant :: Maybe Bool -> LargeT
constant _ =
  ( (1, 2, 3, 4), (5, 6, 7, 8), (9, 10, 11, 12), (13, 14, 15, 16)
  , (17, 18, 19, 20), (21, 22, 23, 24) )

accumulate ::
  HiddenClockResetEnable dom =>
  Signal dom LargeT ->
  Signal dom Int ->
  Signal dom (Unsigned 9)
accumulate a i = (\((x, _, _, _), _, _, _, _, _) y -> x + y) <$> a <*> r
 where
  r = register 3 ((\p q -> p + fromIntegral (hold q)) <$> r <*> i)

topEntity ::
  Clock System ->
  Reset System ->
  Enable System ->
  Signal System Int ->
  Signal System (Unsigned 9)
topEntity clk rst en i = withClockResetEnable clk rst en $
  accumulate (constant <$> (snd <$> ((\s -> (hold s, Nothing)) <$> i))) i
