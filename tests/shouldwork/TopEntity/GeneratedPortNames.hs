-- | Clash generated port names that the user already gave to another port.
module GeneratedPortNames where

import Clash.Explicit.Prelude

topEntity ::
  (Unsigned 8, Unsigned 8) ->
  Unsigned 8 ->
  (Clock System, Reset System, Signal System (Unsigned 8)) ->
  Signal System (Unsigned 8) ->
  Signal System (Unsigned 8)
topEntity (a, b) c (clk, rst, x) y = register clk rst enableGen 0 (pure (a + b * c) + x + y)
{-# OPAQUE topEntity #-}
{-# ANN topEntity
  (Synthesize
    { t_name = "top"
    , t_inputs =
        [ PortProduct "p" []
        , PortName "p_0"
        , PortProduct "q" [PortName "clk", PortName "rst"]
        , PortName "q_0"
        ]
    , t_output = PortName "result"
    }) #-}
