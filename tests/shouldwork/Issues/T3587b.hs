{-# OPTIONS_GHC -O0 #-}

-- | The 'String'-valued method of the dictionary that 'topEntity' passes to
-- 'f' refers to a global. Clash normalized that global, and then failed with
-- an internal error.
module T3587b where

import Clash.Prelude
import T3587.Named

f :: Named a => a -> a
f x = x + 1
{-# OPAQUE f #-}

topEntity :: Unsigned 8 -> Unsigned 8
topEntity = f
