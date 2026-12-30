-- | Clash didn't turn string literals into constructors when a design matched
-- on them. That gave a case-expression on a string in HDL, or crashed the
-- evaluator.
module MatchStringLiteral where

import Clash.Explicit.Testbench
import Clash.Prelude

data Config = Config { name :: String, factor :: Unsigned 8 }

scale :: Config -> Unsigned 8 -> Unsigned 8
scale (Config ('x':rest) n) a | rest == "yz" = a * n
scale _ a = a
{-# OPAQUE scale #-}

-- | Includes the empty string, characters of several bytes, and @\\0@, which GHC
-- also encodes in two bytes
classify :: String -> Unsigned 8
classify s = case s of
  [] -> 1
  [_] -> 2
  'h':'\233':_ -> 3
  '\8364':'\0':'b':[] -> 4
  '\8364':rest | rest == "\128512x" -> 5
  _:_:'c':_ -> 6
  _ -> 7
{-# OPAQUE classify #-}

topEntity :: Unsigned 8 -> (Unsigned 8, Unsigned 8, Vec 7 (Unsigned 8))
topEntity a =
  ( scale (Config "xyz" 3) a
  , scale (Config "xy" 3) a
  ,  a + classify ""
  :> a + classify "a"
  :> a + classify "h\233"
  :> a + classify "\8364\0b"
  :> a + classify "\8364\128512x"
  :> a + classify "abc"
  :> a + classify "ab"
  :> Nil
  )
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst (0 :> 10 :> Nil)
  expectedOutput = outputVerifier' clk rst
    (  (0, 0, 1 :> 2 :> 3 :> 4 :> 5 :> 6 :> 7 :> Nil)
    :> (30, 10, 11 :> 12 :> 13 :> 14 :> 15 :> 16 :> 17 :> Nil)
    :> Nil )
  done = expectedOutput (topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
