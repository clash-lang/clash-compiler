{-|
  Copyright   :  (C) 2026, QBayLogic B.V.
  License     :  BSD2 (see the file LICENSE)
  Maintainer  :  QBayLogic B.V. <devops@qbaylogic.com>

  Tests for "Clash.Normalize.Transformations.XOptimize"
-}

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Clash.Tests.Normalize.Transformations.XOptimize (tests) where

import Data.Default (def)
import qualified Data.HashMap.Strict as HashMap

import Test.Tasty
import Test.Tasty.HUnit

import Clash.Annotations.Primitive (PrimitiveGuard (HasBlackBox))
import Clash.Core.DataCon (DataCon)
import Clash.Core.Name (NameSort (User))
import Clash.Core.Term
  ( Bind (..), IsMultiPrim (..), Pat (..), PrimInfo (..), PrimUnfolding (..)
  , Term (..), WorkInfo (..) )
import Clash.Core.Type (Type, mkFunTy)
import Clash.Core.Var (Id)
import Clash.Driver.Types (ClashEnv (..), ClashOpts (..))
import Clash.Netlist.BlackBox.Types
  (Element (Err), RenderVoid (..), TemplateKind (..))
import Clash.Netlist.Types (BlackBox (..), Usage (..))
import Clash.Normalize.Transformations.XOptimize (xOptimize)
import Clash.Normalize.Types (NormRewrite)
import Clash.Primitives.Types (Primitive (..))
import Clash.Rewrite.StrategyDSL.TH (asRewriteQ)
import Clash.Rewrite.Types (RewriteEnv (..))

import Test.Clash.Rewrite
  ( assertAlphaEq, inScopeOf, intId, intTy, localId, mkDataCon, parseTyConTy
  , runSingleTransformation )

xOptimizeR :: NormRewrite
xOptimizeR = $(asRewriteQ xOptimize)

-- | @T@, a data type with a single constructor 'mkT'
tTy :: Type
tTy = parseTyConTy "T"

-- | @MkT :: Int -> T@
mkT :: DataCon
mkT = mkDataCon "MkT" 1000 [] [] [intTy] tTy

-- | An environment with aggressive X-optimization, in which 'undefinedInt' is a
-- primitive without a defined value
xOptimizeEnv :: RewriteEnv
xOptimizeEnv = def
  { _clashEnv = env
      { envOpts = (envOpts env) { opt_aggressiveXOpt = True }
      , envPrimitives =
          HashMap.singleton "undefinedInt" (HasBlackBox [] undefinedBlackBox) } }
 where
  RewriteEnv{_clashEnv = env} = def
  undefinedBlackBox = BlackBox
    { name = "undefinedInt"
    , workInfo = WorkConstant
    , renderVoid = NoRenderVoid
    , multiResult = False
    , kind = TExpr
    , warning = ()
    , outputUsage = Cont
    , libraries = []
    , imports = []
    , functionPlurality = []
    , includes = []
    , resultNames = []
    , resultInits = []
    , template = BBTemplate [Err Nothing] }

undefinedInt :: Term
undefinedInt =
  Prim (PrimInfo "undefinedInt" intTy WorkConstant SingleResult NoUnfolding)

f, x :: Id
f = localId User "f" 1 (mkFunTy intTy tTy)
x = intId User "x" 2

-- | @case f x of {MkT x -> x; _ -> undefinedInt}@, where the @x@ in the subject
-- is free. The let-binding that 'xOptimize' makes for the pattern variable @x@
-- must not capture it.
subjectCapture :: IO Term
subjectCapture =
  runSingleTransformation xOptimizeEnv def (inScopeOf [f, x]) xOptimizeR $
    Case (App (Var f) (Var x)) intTy
      [(DataPat mkT [] [x], Var x), (DefaultPat, undefinedInt)]

-- | The expected result of 'subjectCapture'
subjectCaptureExpected :: Term
subjectCaptureExpected =
  Let (NonRec subject (App (Var f) (Var x))) $
    Let (NonRec x1 (Case (Var subject) intTy [(DataPat mkT [] [field], Var field)])) $
      Var x1
 where
  subject = localId User "subject" 3 tTy
  x1 = intId User "x" 4
  field = intId User "field" 5

tests :: TestTree
tests =
  testGroup
    "Clash.Tests.Normalize.Transformations.XOptimize"
    [ testCase "xOptimize doesn't capture free variables of the subject" $
        subjectCapture >>= assertAlphaEq subjectCaptureExpected
    ]
