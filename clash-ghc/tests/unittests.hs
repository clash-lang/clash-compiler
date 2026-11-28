module Main where

import Test.Tasty

import qualified Clash.Tests.GHC.Evaluator.Primitive
import qualified Clash.Tests.GHC.Evaluator.Primitives.GHC.Prim

main :: IO ()
main = defaultMain $ testGroup "Unittests"
  [ Clash.Tests.GHC.Evaluator.Primitive.tests
  , Clash.Tests.GHC.Evaluator.Primitives.GHC.Prim.tests
  ]
