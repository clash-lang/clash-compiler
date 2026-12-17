{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NoImplicitPrelude #-}

{-# OPTIONS_GHC -O -ffull-laziness #-}

-- | Compiled into the clash-testsuite library with full laziness, which floats
-- the attribute vectors to top-level bindings. See 'T3583'.
module T3583a where

import Clash.Annotations.SynthesisAttributes
import Clash.Prelude

keepReg ::
  (HiddenClock dom, HiddenEnable dom, NFDataX a) =>
  a -> Signal dom a -> Signal dom a
keepReg initial = annotateReg (BoolAttr "keep" True :> Nil) . delay initial

markDebug :: Signal dom a -> Signal dom a
markDebug = annotate (StringAttr "mark_debug" "true" :> Nil)
