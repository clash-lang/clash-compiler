{-# LANGUAGE TypeFamilies #-}
module NewtypeFunctionInlinedLib where

import Clash.Prelude

type family Forward a
type family Backward a

data Stream (dom :: Domain) a
type instance Forward (Stream dom a) = Signal dom (Maybe a)
type instance Backward (Stream dom a) = Signal dom Bool
type instance Forward (Vec n a) = Vec n (Forward a)
type instance Backward (Vec n a) = Vec n (Backward a)

-- | A newtype of a function, in the style of @clash-protocols@
newtype Circuit a b = Circuit ((Forward a, Backward b) -> (Backward a, Forward b))

(|>) :: Circuit a b -> Circuit b c -> Circuit a c
(Circuit fab) |> (Circuit fbc) = Circuit $ \(s2rAc, r2sAc) ->
  let ~(r2sAb, s2rAb) = fab (s2rAc, r2sBc)
      ~(r2sBc, s2rBc) = fbc (s2rAb, r2sAc)
   in (r2sAb, s2rBc)
infixr 1 |>

mapC :: (a -> b) -> Circuit (Stream dom a) (Stream dom b)
mapC f = Circuit (\(dat, ack) -> (ack, fmap (fmap f) dat))

vecCircuits :: KnownNat n => Vec n (Circuit a b) -> Circuit (Vec n a) (Vec n b)
vecCircuits fs = Circuit (\inps -> unzip $ f <$> fs <*> uncurry zip inps)
 where
  f (Circuit ff) x = ff x

registerC ::
  (HiddenClockResetEnable dom, NFDataX a) =>
  Circuit (Stream dom a) (Stream dom a)
registerC = Circuit (\(dat, ack) -> (ack, register Nothing dat))

select3 ::
  Circuit (Vec 3 (Stream dom (BitVector 8))) (Stream dom (BitVector 8))
select3 = Circuit go
 where
  go (dats, ack) =
    ( repeat ack
    , (\a b c -> a <|> b <|> c)
        <$> (dats !! (0 :: Int)) <*> (dats !! (1 :: Int)) <*> (dats !! (2 :: Int))
    )

-- | Big enough that GHC does not inline it at its use site, with its
-- unfolding still exposed.
debugMux ::
  forall n dom. (HiddenClockResetEnable dom, KnownNat n) =>
  SNat n -> Vec 3 (BitVector 8) ->
  Circuit (Vec 3 (Stream dom (BitVector 8))) (Stream dom (BitVector 8))
debugMux SNat offsets =
  vecCircuits (fmap (\o -> mapC (+ o) |> registerC |> mapC (xor o) |> registerC) offsets)
    |> select3 |> registerC |> mapC (+ natToNum @n) |> registerC
    |> mapC complement |> registerC
{-# INLINABLE debugMux #-}
