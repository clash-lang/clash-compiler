module SignalOfFunctionsNoInline where
import Clash.Explicit.Prelude

step :: Signal System Bool -> Signal System (Unsigned 8 -> Unsigned 8)
step = fmap (\up -> if up then (+ 1) else subtract 1)
{-# NOINLINE step #-}

topEntity :: Signal System Bool -> Signal System (Unsigned 8) -> Signal System (Unsigned 8)
topEntity up x = step up <*> x
