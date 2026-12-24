-- The specializations of 'go' for 'True' and 'False' call each other, and 'self'
-- calls itself. Inlining 'step' and these functions removes the recursion, because
-- 'step' always returns 'False'.
module RecursionRemovedByInlining where

import Clash.Prelude
import Clash.Explicit.Testbench

step :: Unsigned 8 -> (Unsigned 8, Bool)
step x = case scale x of
  (y, more) -> (y + (if y > 9 then y * x - 2 else y * 5), more)

scale :: Unsigned 8 -> (Unsigned 8, Bool)
scale x = (x * 3 + (if x > 4 then x * x - 1 else x + 7), False)

go :: Bool -> Bool -> Unsigned 8 -> Unsigned 8
go True continue x
  | continue = case step x of (y, more) -> go False more (y * 3)
  | otherwise = x + 1
go False continue x
  | continue = case step x of (y, more) -> go True more (y + 3)
  | otherwise = x * 5

self :: Bool -> Unsigned 8 -> Unsigned 8 -> Unsigned 8
self continue x y
  | continue = case step x of (z, more) -> self more (z * 3) (x + y) + x * y
  | otherwise = x * 5 - y

topEntity :: Bool -> Unsigned 8 -> (Unsigned 8, Unsigned 8)
topEntity continue x = (go True continue x, self continue x 7)
{-# OPAQUE topEntity #-}

testBench :: Signal System Bool
testBench = done
 where
  testInput = stimuliGenerator clk rst
    $(listToVecTH [(continue, x :: Unsigned 8) | continue <- [False, True], x <- [0, 3, 5, 200]])
  expectedOutput = outputVerifier' clk rst
    $(listToVecTH ([(1,249),(4,8),(6,18),(201,225),(118,111),(86,97),(152,175),(67,236)] :: [(Unsigned 8, Unsigned 8)]))
  done = expectedOutput (uncurry topEntity <$> testInput)
  clk = tbSystemClockGen (not <$> done)
  rst = systemResetGen
