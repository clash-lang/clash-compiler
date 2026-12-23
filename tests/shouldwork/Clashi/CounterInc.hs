module CounterInc where

import Clash.Prelude

inc :: Unsigned 8 -> Unsigned 8
inc = (+ 1)
