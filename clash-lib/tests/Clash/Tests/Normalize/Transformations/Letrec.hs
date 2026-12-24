{-|
  Copyright   :  (C) 2026, QBayLogic B.V.
  License     :  BSD2 (see the file LICENSE)
  Maintainer  :  QBayLogic B.V. <devops@qbaylogic.com>

  Tests for "Clash.Normalize.Transformations.Letrec"
-}

{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

module Clash.Tests.Normalize.Transformations.Letrec (tests) where

import Data.Default (def)

import Test.Tasty
import Test.Tasty.HUnit

import Clash.Core.Name (NameSort (User))
import Clash.Core.Term (Bind (..), Term (..))
import Clash.Core.Var (Var (varUniq))
import Clash.Core.VarEnv (emptyInScopeSet)
import Clash.Driver.Types (ClashEnv (..), ClashOpts (..), debugNone)
import Clash.Normalize.Transformations.Letrec (flattenLet, topLet)
import Clash.Normalize.Types (NormRewrite)
import Clash.Rewrite.StrategyDSL.TH (asRewriteQ)
import Clash.Rewrite.Types (RewriteEnv (..), RewriteState (..))
import Clash.Rewrite.Util (runRewrite)

import Clash.Util.Supply (freshId, newSupply)

import Test.Clash.Rewrite
  ( assertAlphaEq, assertNoShadowing, assertWellScoped, globalId, inScopeOf
  , intFunTy, intId, intLit, letBinders, parseToTermQQ, runRewriteTest
  , runSingleTransformation, runSingleTransformationDef, showPprU )

flattenLetR, topLetR :: NormRewrite
flattenLetR = $(asRewriteQ flattenLet)
topLetR = $(asRewriteQ topLet)

-- | Applications of the global functions @f@, @g@ and @h@ of type @Int -> Int@
appF, appG, appH :: Term -> Term
appF = App (Var (globalId User "f" 100 (intFunTy 1)))
appG = App (Var (globalId User "g" 101 (intFunTy 1)))
appH = App (Var (globalId User "h" 102 (intFunTy 1)))

-- * topLet (#490)

-- | 'topLet' turns @letrec x = 1 in 2@ into @letrec x = 1; result = 2 in
-- result@. Its new binder must not clash with the binders of the let
-- expression. Before #490, 'topLet' made a new binder using an in-scope set
-- that did not contain them. To make sure the bug shows up, we give @x@ the
-- unique 'topLet' would try first: the first unique of the supply we run it
-- with.
--
-- The invariant checks of 'Clash.Rewrite.Util.apply' would catch the bug too,
-- as they report let-binders that shadow each other (see
-- "Clash.Tests.Rewrite.Util"). We disable them with 'debugNone', so that this
-- tests 'topLet' itself.
--
-- https://github.com/clash-lang/clash-compiler/pull/490
topLetFreshBinder :: Assertion
topLetFreshBinder = do
  supply <- newSupply
  let x = intId User "x" (fst (freshId supply))
  actual <-
    runSingleTransformation envNoChecks def{_uniqSupply = supply}
      emptyInScopeSet topLetR (Let (Rec [(x, intLit 1)]) (intLit 2))
  case actual of
    Let (Rec [(x1, l1), (r, l2)]) (Var res)
      | x1 == x, l1 == intLit 1, l2 == intLit 2, res == r ->
          assertBool
            ("topLet reused the unique of an existing let-binder:\n" <> showPprU actual)
            (varUniq r /= varUniq x)
    _ -> assertFailure ("Unexpected result of topLet:\n" <> showPprU actual)
 where
  env = _clashEnv def
  envNoChecks =
    def { _clashEnv = env { envOpts = (envOpts env) { opt_debug = debugNone } } }

tests :: TestTree
tests =
  testGroup
    "Clash.Tests.Normalize.Transformations.Letrec"
    [ testCase "topLet does not reuse the unique of a let-binder (#490)"
        topLetFreshBinder

    -- #1766 / #1837: 'flattenLet' did not flatten a let-expression whose body
    -- is another let-expression. Doing so requires deshadowing the inner
    -- bindings, as they may reuse uniques of the outer ones. Unflattened, and
    -- with shadowing binders, Clash generated duplicate signal names.
    -- https://github.com/clash-lang/clash-compiler/pull/1837
    , testCase "flattenLet deshadows when flattening nested letrec (#1837)" $ do
        actual <- runSingleTransformationDef flattenLetR [parseToTermQQ|
          let
            x_1, y_2 :: Int
            x_1 = f_G y_2
            y_2 = f_G x_1
          in
            let
              x_1, z_3 :: Int
              x_1 = g_G y_2 z_3
              z_3 = g_G x_1 x_1
            in
              h_G x_1 z_3 y_2
        |]
        assertAlphaEq [parseToTermQQ|
          let
            x_1, y_2, x_4, z_3 :: Int
            x_1 = f_G y_2
            y_2 = f_G x_1
            x_4 = g_G y_2 z_3
            z_3 = g_G x_4 x_4
          in
            h_G x_4 z_3 y_2
        |] actual
        assertWellScoped actual

    -- #1837 also made flattening a nested letrec signal a change (it merely
    -- merges two let-expressions, so no other code path in 'flattenLet' does).
    -- Without it, the strategy might not run to a fixed point.
    , testCase "flattenLet signals change when flattening nested letrec (#1837)" $ do
        (_, _, hasChanged) <- runRewriteTest def def $
          runRewrite "flattenLet" emptyInScopeSet flattenLetR [parseToTermQQ|
            let
              a_1, b_2 :: Int
              a_1 = f_G b_2
              b_2 = f_G a_1
            in
              let
                c_3 :: Int
                c_3 = g_G a_1 b_2
              in
                h_G c_3 c_3
          |]
        assertBool "flattenLet did not signal a change" hasChanged

    -- #1103 made 'flattenLet' deshadow a let-expression in the right-hand side
    -- of a let-binding (before merging it into the outer let-expression) only
    -- when one of its binders is already in scope. That set of in-scope
    -- variables must include the context of the let-expression, the outer
    -- binders, /and/ the binders merged in from earlier right-hand sides. Here:
    --
    --   * the binder @x_9@ in @a_1@ is also a free variable (bound in the
    --     context), referred to by @b_2@: not renaming it captures that
    --     reference;
    --   * the binder @u_4@ in @b_2@ was already merged in from @a_1@;
    --   * the binder @a_1@ in @b_2@ is also an outer binder.
    --
    -- https://github.com/clash-lang/clash-compiler/pull/1103
    , testCase "flattenLet deshadows nested let-bindings when needed (#1103)" $ do
        let x = intId User "x" 9
        actual <- runSingleTransformation def def (inScopeOf [x]) flattenLetR
          [parseToTermQQ|
            let
              a_1, b_2 :: Int
              a_1 =
                let
                  x_9, u_4 :: Int
                  x_9 = f_G c_G
                  u_4 = g_G x_9 x_9
                in
                  u_4
              b_2 =
                let
                  u_4, a_1 :: Int
                  u_4 = f_G x_9
                  a_1 = g_G u_4 u_4
                in
                  a_1
            in
              h_G a_1 b_2 x_9
          |]
        assertAlphaEq [parseToTermQQ|
          let
            x_10, u_4, a_1, u_11, a_12, b_2 :: Int
            x_10 = f_G c_G
            u_4 = g_G x_10 x_10
            a_1 = u_4
            u_11 = f_G x_9
            a_12 = g_G u_11 u_11
            b_2 = a_12
          in
            h_G a_1 b_2 x_9
        |] actual
        assertNoShadowing actual
        assertBool "The free variable x_9 is captured" (x `notElem` letBinders actual)

    -- The right-hand side of a non-recursive let-binding can refer to a
    -- variable bound in the context that has the same name as the binder.
    -- 'flattenLet' must deshadow such a let-expression as a non-recursive one:
    -- deshadowing it as a recursive one captures that reference.
    , testCase "flattenLet deshadows a nested non-recursive let" $ do
        let x = intId User "x" 9
            a = intId User "a" 1
        actual <- runSingleTransformation def def (inScopeOf [x]) flattenLetR
          (Let (NonRec a (Let (NonRec x (Var x)) (Var x))) (Var a))
        assertAlphaEq (Var x) actual

    -- 'flattenLet' merges a non-recursive let-binding with the let-expression
    -- in its body, or with one in its right-hand side, into a recursive
    -- let-expression. If the binder shadows a variable that its right-hand side
    -- refers to, 'flattenLet' must rename the binder first.
    , testCase "flattenLet renames a shadowing non-recursive binder (body)" $ do
        let x = intId User "x" 9
            x1 = intId User "x" 1
            y = intId User "y" 2
        actual <- runSingleTransformation def def (inScopeOf [x]) flattenLetR
          (Let (NonRec x (appF (Var x)))
            (Let (NonRec y (appG (Var x))) (appH (Var y))))
        assertAlphaEq
          (Let (Rec [(x1, appF (Var x)), (y, appG (Var x1))]) (appH (Var y)))
          actual

    , testCase "flattenLet renames a shadowing non-recursive binder (right-hand side)" $ do
        let x = intId User "x" 9
            x1 = intId User "x" 1
            a = intId User "a" 2
            b = intId User "b" 3
        actual <- runSingleTransformation def def (inScopeOf [x]) flattenLetR
          (Let
            (NonRec x (Let (Rec [(a, appF (Var x)), (b, appG (Var a))]) (Var b)))
            (appH (Var x)))
        assertAlphaEq
          (Let
            (Rec [(a, appF (Var x)), (b, appG (Var a)), (x1, Var b)])
            (appH (Var x1)))
          actual

    -- 'topLet' makes a non-recursive let-expression recursive, so it must rename
    -- a binder that shadows a variable as well.
    , testCase "topLet renames a shadowing non-recursive binder" $ do
        let x = intId User "x" 9
            x1 = intId User "x" 1
            r = intId User "result" 2
        actual <- runSingleTransformation def def (inScopeOf [x]) topLetR
          (Let (NonRec x (appF (Var x))) (appG (Var x)))
        assertAlphaEq
          (Let (Rec [(x1, appF (Var x)), (r, appG (Var x1))]) (Var r))
          actual
    ]
