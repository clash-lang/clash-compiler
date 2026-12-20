-- | An input port with a synthesis attribute is mapped over.
module AnnotatedPort where

import Clash.Prelude
import Clash.Annotations.SynthesisAttributes

topEntity ::
  Signal System (Unsigned 8) `Annotate` 'StringAttr "mark_debug" "true" ->
  Signal System (Unsigned 8)
topEntity a = fmap (+ 1) a
{-# OPAQUE topEntity #-}
