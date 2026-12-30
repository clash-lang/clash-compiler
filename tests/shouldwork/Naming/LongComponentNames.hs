-- The name of a component specialized on a function includes the name of that
-- function. Nested functions could give names that are too long for a file.
module LongComponentNames where

import Clash.Prelude

type Stage = Unsigned 8 -> Unsigned 8

withRegisterSlice, withParityChecker, withOverflowCheck :: Stage -> Stage
withRegisterSlice next x = if x > 1 then next (x - 1) else x
withParityChecker next x = if x > 2 then next (x * 3) else x
withOverflowCheck next x = if x > 3 then next (x + 1) else x
{-# OPAQUE withRegisterSlice #-}
{-# OPAQUE withParityChecker #-}
{-# OPAQUE withOverflowCheck #-}

increment, decrement :: Stage
increment x = x + 1
decrement x = x - 1
{-# OPAQUE increment #-}
{-# OPAQUE decrement #-}

-- The names of the two stacks only differ after the first 255 characters
topEntity :: Unsigned 8 -> (Unsigned 8, Unsigned 8)
topEntity x = (stack0 x, stack1 x)
 where
  stack0
    = withRegisterSlice $ withParityChecker $ withOverflowCheck
    $ withRegisterSlice $ withParityChecker $ withOverflowCheck
    $ withRegisterSlice $ withParityChecker $ withOverflowCheck
    $ withRegisterSlice $ withParityChecker $ withOverflowCheck
    $ withRegisterSlice $ withParityChecker $ withOverflowCheck
    $ increment
  stack1
    = withRegisterSlice $ withParityChecker $ withOverflowCheck
    $ withRegisterSlice $ withParityChecker $ withOverflowCheck
    $ withRegisterSlice $ withParityChecker $ withOverflowCheck
    $ withRegisterSlice $ withParityChecker $ withOverflowCheck
    $ withRegisterSlice $ withParityChecker $ withOverflowCheck
    $ decrement
