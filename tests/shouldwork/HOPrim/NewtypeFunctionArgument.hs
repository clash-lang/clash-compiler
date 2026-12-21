-- | A partially applied field of a newtype of a function is the function
-- argument of a higher-order primitive.
module NewtypeFunctionArgument where

import Clash.Prelude

newtype Combine = Combine { runCombine :: Unsigned 8 -> Unsigned 8 -> Unsigned 8 }

scaled :: Unsigned 8 -> Combine
scaled a = Combine (\b c -> a + b * c)
{-# OPAQUE scaled #-}

topEntity :: Unsigned 8 -> Unsigned 8 -> Vec 4 (Unsigned 8) -> Vec 4 (Unsigned 8)
topEntity a b xs =
  zipWith (runCombine (scaled a)) xs (map (runCombine (scaled b) 3) xs)
{-# OPAQUE topEntity #-}
