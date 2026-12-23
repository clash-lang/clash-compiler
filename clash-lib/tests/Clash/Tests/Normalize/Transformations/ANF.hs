{-|
  Copyright   :  (C) 2026, QBayLogic B.V.
  License     :  BSD2 (see the file LICENSE)
  Maintainer  :  QBayLogic B.V. <devops@qbaylogic.com>

  Tests for "Clash.Normalize.Transformations.ANF"
-}

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}

module Clash.Tests.Normalize.Transformations.ANF (tests) where

import qualified Control.Lens as Lens
import Data.Default (def)

import Test.Tasty
import Test.Tasty.HUnit

import Clash.Core.DataCon (DataCon)
import Clash.Core.FreeVars (freeLocalIds)
import Clash.Core.Name (NameSort (User), noSrcSpan)
import Clash.Core.Term
  ( Bind (..), IsMultiPrim (SingleResult), Pat (DataPat), PrimInfo (..)
  , PrimUnfolding (NoUnfolding), Term (..), WorkInfo (WorkVariable), mkApps )
import Clash.Core.Type (Type (..), mkFunTy)
import Clash.Core.Var (Id, Var (varUniq))
import Clash.Core.VarEnv (emptyInScopeSet)
import Clash.Normalize.Transformations.ANF (makeANF, nonRepANF)
import Clash.Normalize.Types (NormRewrite)
import Clash.Rewrite.Combinators ((>->))
import Clash.Rewrite.StrategyDSL.TH (asRewriteQ)
import Clash.Rewrite.Types (RewriteState (..))
import Clash.Unique (Unique)
import Clash.Util.Supply (Supply, newSupply)

import Test.Clash.Rewrite
  ( assertAlphaEq, assertErrorContainsIO, assertNoFreeLocals, assertNoShadowing
  , globalId, inScopeOf, intFunTy, intId, intLit, intTy, letBinders, localId
  , mkDataCon, parseTyConTy, runSingleTransformation, showPprU, tyVar )

nonRepANFR :: NormRewrite
nonRepANFR = $(asRewriteQ nonRepANF)

-- | @MkP :: Int -> (Int -> Int) -> P@
mkP :: DataCon
mkP = mkDataCon "MkP" 1001 [] [] [intTy, intFunTy 1] (parseTyConTy "P")

-- | @MkP x (let x = u in \\y -> x)@, with the first @x@ free. 'nonRepANF'
-- must not move the first argument under the let-binder @x@.
nonRepANFCapture :: IO Term
nonRepANFCapture =
  runSingleTransformation def def (inScopeOf [u, x]) nonRepANFR $
    mkApps (Data mkP)
      [ Left (Var x)
      , Left (Let (NonRec x (Var u)) (Lam y (Var x))) ]
 where
  u = intId User "u" 1
  x = intId User "x" 2
  y = intId User "y" 3

-- | The expected result of 'nonRepANFCapture'
nonRepANFCaptureExpected :: Term
nonRepANFCaptureExpected =
  Let (NonRec x1 (Var u))
    (mkApps (Data mkP) [Left (Var x), Left (Lam y (Var x1))])
 where
  u = intId User "u" 1
  x = intId User "x" 2
  y = intId User "y" 3
  x1 = intId User "x" 4

-- * makeANF

-- | Global function @k :: Int -> Int -> Int@
kId :: Id
kId = globalId User "k" 33 (intFunTy 2)

-- | Global function @h :: Int -> Int@
hId :: Id
hId = globalId User "h" 50 (intFunTy 1)

xId :: Id
xId = intId User "x" 31

-- | @k (h x) (let b = 3 in b)@, where @b@ has the given unique. ANF let-binds
-- @h x@ and lifts @b@ into the same let-expression.
anfTerm :: Unique -> Term
anfTerm bUniq =
  mkApps (Var kId)
    [ Left (App (Var hId) (Var xId))
    , Left (Let (Rec [(b, intLit 3)]) (Var b)) ]
 where
  b = intId User "b" bUniq

-- | Run 'makeANF' on a term, with the given unique supply
runANF :: Supply -> Term -> IO Term
runANF supply =
  runSingleTransformation def def{_uniqSupply = supply} (inScopeOf [xId]) makeANF

-- | ANF creates new let-binders and moves all existing let-binders into a
-- single let-expression. It used to pick uniques for the new binders that only
-- avoided the free variables, not the bound variables of the expression, so a
-- new binder could get the same unique as an existing one.
--
-- To provoke this, we first run ANF to find out which unique the binder for
-- @h x@ gets, and then run it again, with the same unique supply, on a term in
-- which the existing let-binder has exactly that unique.
--
-- https://github.com/clash-lang/clash-compiler/commit/63827c31fff4ab27005f25cb027969f8805d646d
anfDoesNotDuplicateBinders :: Assertion
anfDoesNotDuplicateBinders = do
  supply <- newSupply
  res1 <- runANF supply (anfTerm 1000)
  appArg <- case filter ((/= 1000) . varUniq) (letBinders res1) of
    [i] -> pure i
    _ -> assertFailure ("ANF did not let-bind h x:\n" <> showPprU res1)
  res2 <- runANF supply (anfTerm (varUniq appArg))
  assertEqual ("Number of let-binders in:\n" <> showPprU res2)
    2 (length (letBinders res2))
  assertNoShadowing res2

-- | ANF moves all let-bindings it creates to the root of the term. It used to
-- also let-bind expressions referring to local variables that would not end up
-- in scope there, introducing free variables. Today, ANF relies on
-- 'nonRepANF', which runs right before it, to turn non-representable arguments
-- of primitives and constructors, such as lambdas, into applications of new
-- global functions. This checks that the two together don't let-bind @h z@ in
-- @p (\\z -> k (h z) z)@ outside of the lambda binding @z@.
--
-- https://github.com/clash-lang/clash-compiler/commit/36d60f54bf90f03b0cbf2d291f6411252c86dc7f
anfDoesNotLiftOutOfLambdas :: Assertion
anfDoesNotLiftOutOfLambdas = do
  supply <- newSupply
  let p = PrimInfo
        { primName = "p"
        , primType = mkFunTy (intFunTy 1) intTy
        , primWorkInfo = WorkVariable
        , primMultiResult = SingleResult
        , primUnfolding = NoUnfolding }
      z = intId User "z" 71
      cf = globalId User "top" 42 (intFunTy 1)
      tm = App (Prim p) (Lam z (mkApps (Var kId) [Left (App (Var hId) (Var z)), Left (Var z)]))
      st = def{_curFun = (cf, noSrcSpan), _uniqSupply = supply}
  runSingleTransformation def st emptyInScopeSet (nonRepANFR >-> makeANF) tm
    >>= assertNoFreeLocals

-- | Bindings collected from the body of a lambda would end up outside of the
-- scope of its binder. Normalization should have removed all lambdas, other
-- than the leading ones, before ANF runs, so ANF rejects them. This runs ANF
-- on @p arg@, for a global function @p@.
anfRejectsNestedLambda :: Type -> Term -> Assertion
anfRejectsNestedLambda argTy arg =
  assertErrorContainsIO "ANF encountered a nested lambda" $
    runSingleTransformation def def emptyInScopeSet makeANF (App (Var p) arg)
 where
  p = globalId User "p" 99 (mkFunTy argTy intTy)

-- | @\\z -> h z@
nestedLam :: Term
nestedLam = Lam z (App (Var hId) (Var z))
 where
  z = intId User "z" 71

-- | @/\\a -> 1@
nestedTyLam :: Term
nestedTyLam = TyLam (tyVar User "a" 72) (intLit 1)

-- | @case s of MkE (y :: a) (n :: Int) -> body@, where @MkE :: forall a. a ->
-- Int -> E@ binds the existential type variable @a@.
existentialCase :: (Type -> Id -> Term) -> Term
existentialCase body =
  Case (Var s) intTy [(DataPat mkE [a] [y, n], body (VarTy a) n)]
 where
  a = tyVar User "a" 80
  mkE = mkDataCon "MkE" 1002 [] [a] [VarTy a, intTy] (parseTyConTy "E")
  s = localId User "s" 81 (parseTyConTy "E")
  y = localId User "y" 82 (VarTy a)
  n = intId User "n" 83

-- | Global function @p :: forall b. Int@
pId :: Id
pId = globalId User "p" 84 (ForAllTy (tyVar User "b" 85) intTy)

-- | Run 'makeANF' on 'existentialCase'
runExistentialANF :: (Type -> Id -> Term) -> IO Term
runExistentialANF body =
  runSingleTransformation def def (inScopeOf [s]) makeANF (existentialCase body)
 where
  s = localId User "s" 81 (parseTyConTy "E")

-- | @case s of MkF \@a -> body@, where @MkF :: forall a. F@ binds the
-- existential type variable @a@, which none of its fields mention.
unusedExistentialCase :: (Type -> Term) -> Term
unusedExistentialCase body =
  Case (Var s) intTy [(DataPat mkF [a] [], body (VarTy a))]
 where
  a = tyVar User "a" 90
  mkF = mkDataCon "MkF" 1003 [] [a] [] (parseTyConTy "F")
  s = localId User "s" 91 (parseTyConTy "F")

-- | Run 'makeANF' on 'unusedExistentialCase'
runUnusedExistentialANF :: (Type -> Term) -> IO Term
runUnusedExistentialANF body =
  runSingleTransformation def def (inScopeOf [s, xId]) makeANF (unusedExistentialCase body)
 where
  s = localId User "s" 91 (parseTyConTy "F")

-- | Run 'makeANF' on @k e (let m = h x in m)@, where @m@ has the given
-- unique. ANF moves the let-binding of @m@ to the top of the term, next to
-- the expressions it moves out of @e@.
runANFBesideLet :: Unique -> Term -> IO Term
runANFBesideLet mUniq e =
  runSingleTransformation def def (inScopeOf (Lens.toListOf freeLocalIds tm)) makeANF tm
 where
  m = intId User "m" mUniq
  tm = mkApps (Var kId) [Left e, Left (Let (Rec [(m, App (Var hId) (Var xId))]) (Var m))]

tests :: TestTree
tests =
  testGroup
    "Clash.Tests.Normalize.Transformations.ANF"
    -- 'nonRepANF' moved the let-bindings out of a non-representable argument
    -- of a data constructor without renaming them. They could then capture
    -- free variables of the other arguments.
    -- https://github.com/clash-lang/clash-compiler/pull/1071
    [ testCase "nonRepANF deshadows let-bindings (#1071)" $
        nonRepANFCapture >>= assertAlphaEq nonRepANFCaptureExpected
    , testCase "ANF does not duplicate binders"
        anfDoesNotDuplicateBinders
    , testCase "ANF does not lift expressions out of lambdas"
        anfDoesNotLiftOutOfLambdas
    , testCase "ANF rejects nested lambdas"
        (anfRejectsNestedLambda (intFunTy 1) nestedLam)
    , testCase "ANF rejects nested type lambdas"
        (anfRejectsNestedLambda (ForAllTy (tyVar User "a" 72) intTy) nestedTyLam)
      -- ANF keeps the pattern variables of an alternative with existentials
      -- bound in the alternative, so it can't let-bind @h n@ at the top.
    , testCase "ANF rejects moving expressions out of alternatives with existentials" $
        assertErrorContainsIO "ANF moved expressions out of the scope of variables they use" $
          runExistentialANF (\_ n -> mkApps (Var kId) [Left (App (Var hId) (Var n)), Left (Var n)])
      -- The same for an expression that only uses the existential type variable
    , testCase "ANF rejects moving type variables out of alternatives with existentials" $
        assertErrorContainsIO "ANF moved expressions out of the scope of variables they use" $
          runExistentialANF (\a n -> mkApps (Var kId) [Left (TyApp (Var pId) a), Left (Var n)])
    , testCase "ANF keeps alternatives with existentials" $
        runExistentialANF (\_ n -> mkApps (Var kId) [Left (Var n), Left (Var n)])
          >>= assertAlphaEq (existentialCase (\_ n -> mkApps (Var kId) [Left (Var n), Left (Var n)]))
      -- ANF can never let-bind the existential type variables themselves, also
      -- not when no pattern variable has a type that mentions them.
    , testCase "ANF rejects moving type variables out of alternatives with unused existentials" $
        assertErrorContainsIO "ANF moved expressions out of the scope of variables they use" $
          runUnusedExistentialANF (\a -> App (Var hId) (TyApp (Var pId) a))
      -- The same when the whole alternative is moved
    , testCase "ANF rejects moving alternatives that use an existential" $
        assertErrorContainsIO "ANF moved expressions out of the scope of variables they use" $
          runUnusedExistentialANF (TyApp (Var pId))
    , testCase "ANF moves expressions that don't use the existential" $
        let c = intId User "c" 92 in
        runUnusedExistentialANF (\_ -> App (Var hId) (Var xId))
          >>= assertAlphaEq
                (Let (Rec [(c, App (Var hId) (Var xId))]) (unusedExistentialCase (\_ -> Var c)))
      -- ANF finds the variables above because they end up free. It gives all
      -- binders their own unique first, so that a let-binder with the unique
      -- of such a variable can't capture it. Here @m@ has the unique of @n@.
    , testCase "ANF rejects moving expressions even if a let-binder has the unique of their variable" $
        assertErrorContainsIO "ANF moved expressions out of the scope of variables they use" $
          runANFBesideLet 83 $
            existentialCase (\_ n -> mkApps (Var kId) [Left (App (Var hId) (Var n)), Left (Var n)])
      -- The same for a let-binder with the unique of the type variable @a@
    , testCase "ANF rejects moving type variables even if a let-binder has their unique" $
        assertErrorContainsIO "ANF moved expressions out of the scope of variables they use" $
          runANFBesideLet 90 $
            unusedExistentialCase (\a -> App (Var hId) (TyApp (Var pId) a))
    ]
