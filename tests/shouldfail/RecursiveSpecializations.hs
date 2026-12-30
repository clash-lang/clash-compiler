-- 'go' is specialized on both of its first arguments. The two specializations
-- call each other, but neither calls itself.
module RecursiveSpecializations where

import Clash.Prelude

go :: Bool -> Unsigned 8 -> Unsigned 8
go True x = if x == 0 then 0 else go False (x - 1) * 3
go False x = if x == 0 then 1 else go True (x - 1) + 1

topEntity :: Unsigned 8 -> Unsigned 8
topEntity = go True
