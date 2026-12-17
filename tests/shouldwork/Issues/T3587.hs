{-# OPTIONS_GHC -O0 #-}

-- | Clash normalized the 'String'-valued method of the dictionary that
-- 'topEntity' passes to 'f', and then failed with an internal error.
module T3587 where

import Clash.Prelude
import T3587.Named

f :: Named a => a -> a
f x = x + 1
{-# OPAQUE f #-}

topEntity :: Signed 8 -> Signed 8
topEntity = f
