{-|
  Copyright  :  (C) 2012-2016, University of Twente,
                    2016-2017, Myrtle Software Ltd,
                    2017-2018, Google Inc.,
                    2021,2026, QBayLogic B.V.
  License    :  BSD2 (see the file LICENSE)
  Maintainer :  QBayLogic B.V. <devops@qbaylogic.com>
  The separating arguments transformation
-}

{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

module Clash.Normalize.Transformations.SeparateArgs
  ( separateArguments
  , separateArgumentsLambdaWorker
  , separateArgumentsSpineWorker
  , inlineSplitProduct
  , inlineSplitProductWorker
  ) where

import qualified Control.Lens as Lens
import Control.Monad.Extra (andM)
import Control.Monad.Writer (listen)
import qualified Data.Either as Either
import qualified Data.List as List
import qualified Data.Monoid as Monoid
import GHC.Stack (HasCallStack)

import Clash.Core.HasFreeVars (notElemFreeVars)
import Clash.Core.HasType
import Clash.Core.Name (Name(..))
import Clash.Core.Subst (extendIdSubst, mkSubst, substTm)
import Clash.Core.Term
  ( Bind, LetBinding, Term(..), collectArgs, collectArgsTicks, mkApps, mkLams
  , mkTicks, stripTicks)
import Clash.Core.Type
  (Type, coreView, mkPolyFunTy, splitCoreFunForallTy, tyView)
import Clash.Core.TyCon (TyConMap)
import Clash.Core.Util (Projections (..), shouldSplit, shouldSplitTy)
import Clash.Core.Var (Id, TyVar, Var (..), isGlobalId, mkLocalId)
import Clash.Core.VarEnv (extendInScopeSet, uniqAway)
import Clash.Normalize.Types (NormRewrite, NormalizeSession)
import Clash.Rewrite.StrategyDSL
  ( Transformation, onAppNode, onLam, onLet, onTickNode, onTyAppNode, onVarNode
  , toTransformation)
import Clash.Rewrite.Types
  (TransformContext(..), bindings, tcCache, workFreeBinders)
import Clash.Rewrite.Util (changed, inlineBinders, mkDerivedName)
import Clash.Rewrite.WorkFree (isWorkFree)

-- | Split apart (global) function arguments that contain types that we
-- want to separate off, e.g. Clocks. Works on both the definition side (i.e. the
-- lambda), and the call site (i.e. the application of the global variable). e.g.
-- turns
--
-- > f :: (Clock System, Reset System) -> Signal System Int
--
-- into
--
-- > f :: Clock System -> Reset System -> Signal System Int
separateArguments :: Transformation
separateArguments = toTransformation "separateArguments"
  (  onLam 'separateArgumentsLambdaWorker
  <> onVarNode 'separateArgumentsSpineWorker
  <> onAppNode 'separateArgumentsSpineWorker
  <> onTyAppNode 'separateArgumentsSpineWorker
  <> onTickNode 'separateArgumentsSpineWorker)

-- | The 'Lam' handler of 'separateArguments'.
separateArgumentsLambdaWorker
  :: HasCallStack
  => TransformContext -> Term -> Id -> Term -> NormalizeSession Term
separateArgumentsLambdaWorker ctx node b eb = do
  tcm <- Lens.view tcCache
  case separateLambda tcm ctx b eb of
    Just e1 -> changed e1
    Nothing -> return node
{-# SCC separateArgumentsLambdaWorker #-}

-- | The application spine ('Var', 'App', 'TyApp', 'Tick') handler of
-- 'separateArguments'.
separateArgumentsSpineWorker :: HasCallStack => NormRewrite
separateArgumentsSpineWorker (TransformContext is0 _) e@(collectArgsTicks -> (Var g, args, ticks))
  | isGlobalId g = do
  tcm <- Lens.view tcCache
  -- We ensure that both the type of the global variable reference is updated
  -- to take into account the changed arguments, and that we apply the global
  -- function with the split apart arguments.
  --
  -- Some arguments can be behind a newtype in the type of the function, so we
  -- need to look through newtypes to get the types of all arguments.
  let (argTys0,resTy) = splitCoreFunForallTy tcm (coreTypeOf g)
  (concat -> args1, Monoid.getAny -> hasChanged)
    <- listen (mapM (uncurry splitArg) (zip argTys0 args))
  if hasChanged then
    let (argTys1,args2) = unzip args1
        -- 'g' can be partially applied, for example as an argument of 'map'
        missingArgTys = drop (length args) argTys0
        gTy = mkPolyFunTy resTy (argTys1 ++ missingArgTys)
    in  return (mkApps (mkTicks (Var g {varType = gTy}) ticks) args2)
  else
    return e

 where
  -- Split a single argument
  splitArg
    :: Either TyVar Type
    -- The quantifier/function argument type of the global variable
    -> Either Term Type
    -- The applied type argument or term argument
    -> NormalizeSession [(Either TyVar Type,Either Term Type)]
  splitArg tv arg@(Right _)    = return [(tv,arg)]
  splitArg ty arg@(Left tmArg) = do
    tcm <- Lens.view tcCache
    let argTy = inferCoreTypeOf tcm tmArg
    case shouldSplit tcm argTy of
      Just (_,Projections projections,_) -> do
        tmArgs <- projections is0 tmArg
        changed (map ((ty,) . Left) tmArgs)
      _ ->
        return [(ty,arg)]

separateArgumentsSpineWorker _ e = return e
{-# SCC separateArgumentsSpineWorker #-}

-- | Worker function of 'separateArguments'.
separateLambda
  :: TyConMap
  -> TransformContext
  -> Id
  -- ^ Lambda binder
  -> Term
  -- ^ Lambda body
  -> Maybe Term
  -- ^ If lambda is split up, this function returns a Just containing the new term
separateLambda tcm ctx@(TransformContext is0 _) b eb0 =
  case shouldSplit tcm (coreTypeOf b) of
    Just (dc, _, argTys) ->
      let
        nm = mkDerivedName ctx (nameOcc (varName b))
        bs0 = map (`mkLocalId` nm) argTys
        (is1, bs1) = List.mapAccumL newBinder is0 bs0
        subst = extendIdSubst (mkSubst is1) b (dc (map Var bs1))
        eb1 = substTm "separateArguments" subst eb0
      in
        Just (mkLams eb1 bs1)
    _ ->
      Nothing
 where
  newBinder isN0 x =
    let
      x' = uniqAway isN0 x
      isN1 = extendInScopeSet isN0 x'
    in
      (isN1, x')
{-# SCC separateLambda #-}

-- | Inline let-bound products that 'separateArguments' would split. The case
-- expressions that project the parts out of such a product then become case
-- expressions of a known constructor, e.g. in:
--
-- > let y = (r, b) in case y of (r1, _) -> writeReg r1 v
inlineSplitProduct :: Transformation
inlineSplitProduct =
  toTransformation "inlineSplitProduct" (onLet 'inlineSplitProductWorker)

-- | The 'Let' handler of 'inlineSplitProduct'.
inlineSplitProductWorker
  :: HasCallStack
  => TransformContext -> Term -> Bind Term -> Term -> NormalizeSession Term
inlineSplitProductWorker = inlineBinders test
 where
  test :: Term -> LetBinding -> NormalizeSession Bool
  test node (i, e)
    | (Data {}, args) <- collectArgs e
    -- The body has to remain a variable
    , not (isBodyOf i node)
    , i `notElemFreeVars` e
    = do
      tcm <- Lens.view tcCache
      let
        argTys = map (inferCoreTypeOf tcm) (Either.lefts args)
        isSplitProduct = any (shouldSplitTy tcm . tyView . coreView tcm) argTys
      bndrs <- Lens.use bindings
      -- The product is inlined at every use, so it shouldn't do any work
      andM [pure isSplitProduct, isWorkFree workFreeBinders tcm bndrs e]
  test _ _ = pure False

  isBodyOf i = \case
    Let _ body | Var j <- stripTicks body -> i == j
    _ -> False
{-# SCC inlineSplitProductWorker #-}
