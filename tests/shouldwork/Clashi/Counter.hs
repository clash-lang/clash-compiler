-- | Generated with @clashi -e :vhdl@ (etc.) instead of @clash --vhdl@. Imports
-- a sibling module, so Clash needs the import paths passed to clashi.
module Counter where

import Clash.Prelude

import CounterInc (inc)

topEntity ::
  Clock System ->
  Reset System ->
  Enable System ->
  Signal System (Unsigned 8)
topEntity = exposeClockResetEnable counter
{-# OPAQUE topEntity #-}

counter :: HiddenClockResetEnable dom => Signal dom (Unsigned 8)
counter = let s = register 0 (inc <$> s) in s
