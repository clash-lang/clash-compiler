{-|
  Copyright  :  (C) 2012-2016, University of Twente,
                    2016-2017, Myrtle Software Ltd,
                    2017-2018, Google Inc.,
                    2021,2026, QBayLogic B.V.
  License    :  BSD2 (see the file LICENSE)
  Maintainer :  QBayLogic B.V. <devops@qbaylogic.com>

  The eta-expansion transformation.
-}

{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

module Clash.Normalize.Transformations.EtaExpand
  ( etaExpandSyn
  , etaExpandSynWorker
  , etaExpansionTL
  ) where

import qualified Control.Lens as Lens
import qualified Data.Maybe as Maybe
import GHC.Stack (HasCallStack)

import Clash.Core.HasType
import Clash.Core.Term
  (Bind(..), CoreContext(..), Term(..), collectArgs, collectTicks, mkLams, mkTicks)
import Clash.Core.TermInfo (isFun)
import Clash.Core.Subst (aeqType, extendIdSubst, mkSubst, substTm)
import Clash.Core.Type (TypeView(..), repView, splitFunTy, tyView)
import Clash.Core.Util (castEqType, mkCast, mkInternalVar)
import Clash.Core.Var (Id, Var(..))
import Clash.Core.VarEnv (elemVarSet, extendInScopeSet, extendInScopeSetList)
import Clash.Normalize.Types (NormRewrite)
import Clash.Rewrite.StrategyDSL
  ( Transformation, onAppNode, onTickNode, onTyAppNode, onVarNode
  , toTransformation
  )
import Clash.Rewrite.Types (TransformContext(..), tcCache, topEntities)
import Clash.Rewrite.Util (changed)
import Clash.Util (curLoc)

-- | Eta-expand functions with a Synthesize annotation, needed to allow such
-- functions to appear as arguments to higher-order primitives.
etaExpandSyn :: Transformation
etaExpandSyn =
  toTransformation "etaExpandSyn"
    (onVarNode 'etaExpandSynWorker <> onAppNode 'etaExpandSynWorker
      <> onTyAppNode 'etaExpandSynWorker <> onTickNode 'etaExpandSynWorker)

-- | The application-spine handler of 'etaExpandSyn'.
etaExpandSynWorker :: HasCallStack => NormRewrite
etaExpandSynWorker (TransformContext is0 ctx) e@(collectArgs -> (Var f, _)) = do
  topEnts <- Lens.view topEntities
  tcm <- Lens.view tcCache
  let isTopEnt = f `elemVarSet` topEnts
      isAppFunCtx =
        \case
          AppFun:_ -> True
          TickC _:c -> isAppFunCtx c
          _ -> False
      argTyM = fmap fst (splitFunTy tcm (inferCoreTypeOf tcm e))
  case argTyM of
    Just argTy | isTopEnt && not (isAppFunCtx ctx) -> do
      newId <- mkInternalVar is0 "arg" argTy
      changed (Lam newId (App e (Var newId)))
    _ -> return e

etaExpandSynWorker _ e = return e
{-# SCC etaExpandSynWorker #-}

stripLambda :: Term -> ([Id], Term)
stripLambda (Lam bndr e) =
  let (bndrs, e') = stripLambda e
   in (bndr : bndrs, e')

stripLambda e = ([], e)

-- | Eta-expand top-level lambda's (DON'T use in a traversal!)
etaExpansionTL :: HasCallStack => NormRewrite
etaExpansionTL (TransformContext is0 ctx) (Lam bndr e) = do
  let ctx' = TransformContext (extendInScopeSet is0 bndr) (LamBody bndr : ctx)
  e' <- etaExpansionTL ctx' e
  return $ Lam bndr e'

etaExpansionTL (TransformContext is0 ctx) (Let (NonRec i x) e) = do
  let ctx' = TransformContext (extendInScopeSet is0 i) (LetBody [(i,x)] : ctx)
  e' <- etaExpansionTL ctx' e
  case stripLambda e' of
    (bs@(_:_),e2) -> do
      let e3 = Let (NonRec i x) e2
      changed (mkLams e3 bs)
    _ -> return (Let (NonRec i x) e')

etaExpansionTL (TransformContext is0 ctx) (Let (Rec xes) e) = do
  let bndrs = map fst xes
      ctx' = TransformContext (extendInScopeSetList is0 bndrs) (LetBody xes : ctx)
  e' <- etaExpansionTL ctx' e
  case stripLambda e' of
    (bs@(_:_),e2) -> do
      let e3 = Let (Rec xes) e2
      changed (mkLams e3 bs)
    _ -> return (Let (Rec xes) e')

-- Push a cast between function types under the lambda it wraps, so the
-- lambda keeps its binder:
--
-- > (λ(x :: a) -> e) ▷ (a -> b) ~ (a' -> b')  ⇒  λ(x :: a') -> e[x := x ▷ a' ~ a] ▷ b ~ b'
etaExpansionTL ctx0@(TransformContext is0 _) e0@(Cast (collectTicks -> (Lam bndr e, ticks)) from to) = do
  tcm <- Lens.view tcCache
  case (splitFunTy tcm from, splitFunTy tcm to) of
    (Just (argFrom, resFrom), Just (argTo, resTo))
      | castEqType tcm argFrom argTo ->
          changed =<< etaExpansionTL ctx0
            (Lam bndr (mkTicks (mkCast tcm e resFrom resTo) ticks))
      | otherwise -> do
          let bndr1 = bndr {varType = argTo}
              subst = extendIdSubst (mkSubst (extendInScopeSet is0 bndr1)) bndr
                        (mkCast tcm (Var bndr1) argTo argFrom)
              e1 = substTm "etaExpansionTL" subst e
          changed =<< etaExpansionTL ctx0
            (Lam bndr1 (mkTicks (mkCast tcm e1 resFrom resTo) ticks))
    _ -> etaExpansionTLGeneric ctx0 e0

etaExpansionTL ctx0 e = etaExpansionTLGeneric ctx0 e
{-# SCC etaExpansionTL #-}

-- | Eta-expand a top-level term that is not a lambda or a let-binding
etaExpansionTLGeneric :: HasCallStack => NormRewrite
etaExpansionTLGeneric ctx0@(TransformContext is0 ctx) e
  = do
    tcm <- Lens.view tcCache
    let ty = inferCoreTypeOf tcm e
    if isFun tcm e
      then do
        let argTy = ( fst
                    . Maybe.fromMaybe (error $ $(curLoc) ++ "etaExpansion splitFunTy")
                    . splitFunTy tcm
                    ) ty
        newId <- mkInternalVar is0 "arg" argTy
        let ctx' = TransformContext (extendInScopeSet is0 newId) (LamBody newId : ctx)
        e' <- etaExpansionTL ctx' (App e (Var newId))
        changed (Lam newId e')
      else case tyView (repView tcm ty) of
        -- A binder whose result is a newtype of a function type (e.g.
        -- @newtype Circuit .. = Circuit (.. -> ..)@) is eta-expanded through
        -- the newtype by casting; in HDL its interface is that of the
        -- function it wraps.
        FunTy {} | tyR <- repView tcm ty, not (ty `aeqType` tyR) -> do
          e1 <- etaExpansionTL ctx0 (mkCast tcm e ty tyR)
          changed e1
        _ -> return e
