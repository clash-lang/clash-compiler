-- | Clash splits a product with a clock into separate ports. That would silently
-- drop the attribute.
module ProductWithClock where

import Clash.Annotations.SynthesisAttributes
import Clash.Explicit.Prelude

topEntity ::
  (Clock System, Signal System (Unsigned 8)) `Annotate` 'BoolAttr "keep" 'True ->
  Signal System (Unsigned 8)
topEntity (clk, x) = delay clk enableGen 3 x
{-# OPAQUE topEntity #-}
