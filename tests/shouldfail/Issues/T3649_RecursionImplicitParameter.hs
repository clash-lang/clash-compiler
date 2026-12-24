{-# LANGUAGE ImplicitParams #-}

-- | Clash took the recursive call for one with the same arguments, because it
-- assumed that dictionaries of the same type are equal. That doesn't hold for
-- implicit parameters.
module T3649_RecursionImplicitParameter where

import Clash.Explicit.Prelude

type Parameters =
  (?a :: Signal System (Unsigned 8), ?b :: Signal System (Unsigned 8))

f :: Parameters => Clock System -> Signal System (Unsigned 8)
f clk = delay clk enableGen 0 (?a + (let ?a = ?b in f clk))
{-# OPAQUE f #-}

topEntity ::
  Clock System ->
  Signal System (Unsigned 8) ->
  Signal System (Unsigned 8) ->
  Signal System (Unsigned 8)
topEntity clk a b = let { ?a = a; ?b = b } in f clk
