module Main where

import Test.Tasty

import qualified Clash.Tests.GHC.Evaluator.Primitive
import qualified Clash.Tests.GHC.Evaluator.Primitives.GHC.Base
import qualified Clash.Tests.GHC.Evaluator.Primitives.GHC.Classes
import qualified Clash.Tests.GHC.Evaluator.Primitives.GHC.Num
import qualified Clash.Tests.GHC.Evaluator.Primitives.GHC.Num.Integer
import qualified Clash.Tests.GHC.Evaluator.Primitives.GHC.Prim

main :: IO ()
main = defaultMain $ testGroup "Unittests"
  [ Clash.Tests.GHC.Evaluator.Primitive.tests
  , Clash.Tests.GHC.Evaluator.Primitives.GHC.Base.tests
  , Clash.Tests.GHC.Evaluator.Primitives.GHC.Classes.tests
  , Clash.Tests.GHC.Evaluator.Primitives.GHC.Num.tests
  , Clash.Tests.GHC.Evaluator.Primitives.GHC.Num.Integer.tests
  , Clash.Tests.GHC.Evaluator.Primitives.GHC.Prim.tests
  ]
