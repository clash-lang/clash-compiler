-- | The constant @big@ has 90 billion bits, but it's only used in a branch that
-- is never taken. So Clash shouldn't evaluate it.
module ConstantInDroppedBranch where

import Clash.Prelude

data Config = Config Int (Unsigned 8 -> Unsigned 8)

config :: Int -> Config
config n = Config n (+ 1)
{-# OPAQUE config #-}

apply :: Config -> Int -> Unsigned 8 -> Unsigned 8
apply c m x =
  case c of
    Config 0 g -> g x
    Config _ g -> g (x + big)
 where
  big = fromInteger (shiftL 1 (m * m) + 5)
{-# NOINLINE apply #-}

topEntity :: Unsigned 8 -> Unsigned 8
topEntity = apply (config 0) 300000
