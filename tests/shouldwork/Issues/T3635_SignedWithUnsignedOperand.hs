{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TemplateHaskell #-}

-- | (System)Verilog computes a whole expression as unsigned if one operand or
-- one alternative is unsigned. The HDL for an undefined value, 'fromEnum',
-- comparisons of 'Natural', 'textract' and a field with an attribute or a custom
-- bit representation was unsigned, even if its type is signed. A shift next to it
-- then shifted in zeros.
module T3635_SignedWithUnsignedOperand where

import Clash.Annotations.BitRepresentation
import Clash.Annotations.SynthesisAttributes
import Clash.Explicit.Testbench
import Clash.Prelude
import GHC.Exts (Int (I#))
import GHC.Num.Natural (Natural, naturalGt#)

data P = P (Signed 4) (Signed 3)
{-# ANN module (DataReprAnn $(liftQ [t|P|]) 7
  [ConstrRepr 'P 0b0 0b0 [0b1010101, 0b0101010]]) #-}

mkP :: Signed 4 -> Signed 3 -> P
mkP = P
{-# OPAQUE mkP #-}

data Q = Q (Signed 8 `Annotate` 'StringAttr "keep" "true") (Signed 8)
  deriving (Generic, NFDataX)

mkQ :: Signed 8 -> Signed 8 -> Q
mkQ = Q
{-# OPAQUE mkQ #-}

topEntity ::
  Unsigned 4 ->
  Signed 8 ->
  RTree 1 (Signed 8) ->
  Natural ->
  Natural ->
  ( (Signed 8, Signed 8)
  , (Int, Int, Int, Int)
  , (Signed 4, Signed 8)
  , (Signed 8, Signed 8)
  )
topEntity a s t n m =
  ( ( if a >= 3 then shiftR s 1 else errorX "undefined"
    , if a >= 3 then s `quot` 3 else errorX "undefined"
    )
  , ( if a == 3 then fromEnum a else fromEnum s `quot` 3
    , if a == 3 then fromEnum (pack a) else fromEnum s `rem` 3
    , if a == 3 then fromEnum (bitCoerce a :: Index 16) else fromEnum s `quot` 7
    , if a == 3 then I# (naturalGt# n m) else shiftR (fromEnum s) 1
    )
  , (if a == 3 then p else shiftR q 1, if a == 3 then r1 else shiftR s 2)
  , (shiftR (textract l) 1, textract r `quot` 3)
  )
 where
  P p _ = mkP (truncateB s) 0
  Q r1 _ = mkQ s 0
  q = truncateB s :: Signed 4
  (l, r) = tsplit t
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  tree x y = RBranch (RLeaf x) (RLeaf y)
  testInput = stimuliGenerator clk rst
    $  (4, -3, tree (-3) (-100), 4, 2)
    :> (15, -128, tree 100 100, 15, 2)
    :> (3, -7, tree (-1) (-128), 3, 2)
    :> (7, 77, tree (-128) (-3), 7, 2)
    :> Nil
  expectedOutput = outputVerifier' clk rst
    $  ((-2, -1), (-1, 0, 0, -2), (-2, -1), (-2, -33))
    :> ((-64, -42), (-42, -2, -18, -64), (0, -32), (50, 33))
    :> ((-4, -2), (3, 3, 3, 1), (-7, -7), (-1, -42))
    :> ((38, 25), (25, 2, 11, 38), (-2, 19), (-64, -1))
    :> Nil
  done = expectedOutput ((\(a, s, t, n, m) -> topEntity a s t n m) <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
{-# OPAQUE testBench #-}
