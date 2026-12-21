{-|
  Copyright  :  (C) 2012-2016, University of Twente,
                    2016-2017, Myrtle Software Ltd,
                    2017-2022, Google Inc.,
                    2021-2026, QBayLogic B.V.
  License    :  BSD2 (see the file LICENSE)
  Maintainer :  QBayLogic B.V. <devops@qbaylogic.com>

  Transformations for inlining
-}

{-# LANGUAGE CPP #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NondecreasingIndentation #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

module Clash.Normalize.Transformations.Inline
  ( bindConstantVar
  , bindConstantVarWorker
  , inlineBndrsCleanup
  , inlineCast
  , inlineCastWorker
  , inlineCastNonRep
  , inlineCastNonRepWorker
  , inlineCleanup
  , inlineCleanupWorker
  , collapseRHSNoops
  , collapseRHSNoopsWorker
  , inlineNonRep
  , inlineOrLiftNonRep
  , inlineOrLiftNonRepWorker
  , inlineSimIO
  , inlineSimIOWorker
  , inlineSmall
  , inlineSmallWorker
  , inlineWorkFree
  , inlineWorkFreeWorker
  ) where

import Control.Lens ((%=))
import qualified Control.Lens as Lens
import qualified Control.Monad as Monad
import Control.Monad ((>=>))
import Control.Monad.Extra (anyM)
import Control.Monad.Trans.Maybe (MaybeT(..))
import Control.Monad.Writer (lift,listen)
import Data.Default (Default(..))
import Data.Either  (lefts, rights)
import qualified Data.HashMap.Lazy as HashMap
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import qualified Data.Maybe as Maybe
import qualified Data.Monoid as Monoid (Any(..))
import qualified Data.Text as Text
import qualified Data.Text.Extra as Text
import GHC.Stack (HasCallStack)
import GHC.BasicTypes.Extra (isNoInline)
import GHC.Types.Basic (InlineSpec(..))

import qualified Clash.Explicit.SimIO as SimIO
import qualified Clash.Sized.Internal.BitVector as BV (Bit(Bit), BitVector(BV), xToBV)

import Clash.Annotations.Primitive (extractPrim)
import Clash.Core.DataCon (DataCon(..))
import Clash.Core.FreeVars
  (countFreeOccurances, freeLocalIds, typeFreeVars)
import Clash.Core.HasFreeVars
import Clash.Core.HasType
import Clash.Core.Name
  (Name(..), NameSort(..), appendToName, mkUnsafeInternalName)
import Clash.Core.Pretty (PrettyOptions(..), showPpr, showPpr')
import Clash.Core.Subst
import qualified Clash.Core.Term as Term
import Clash.Core.Term
  ( Bind, CoreContext(..), Pat(..), PrimInfo(..), Term(..), TickInfo, WorkInfo(..)
  , bindToList, collectArgs, collectArgsTicks, collectTicks, mkAbstraction
  , mkApps , mkTicks, stripCastsAndTicks, stripTicks)
import Clash.Core.TermInfo (isLocalVar, isLocalVarCast, termSizeSmallerThan)
import Clash.Core.TyCon (AlgTyConRhs(..), TyCon(..), TyConMap)
import Clash.Core.Type
  (Type, TypeView(..), isClassTy, isPolyFunCoreTy, mkFunTy, normalizeType, splitFunTy
  , tyView)
import Clash.Core.Util (isSignalType, primUCo, renameIds)
import qualified Clash.Data.UniqMap as UniqMap
import Clash.Core.Var (Id, Var(..), isGlobalId, isLocalId)
import Clash.Core.VarEnv
  ( InScopeSet, VarEnv, VarSet, elemUniqInScopeSet, elemVarEnv, elemVarSet
  , eltsVarEnv, emptyVarEnv, extendInScopeSetList, extendVarEnv
  , foldlWithUniqueVarEnv', lookupVarEnv, lookupVarEnvDirectly, mkVarEnv, mkVarSet
  , notElemVarSet, nullVarEnv, unionVarEnv, unionVarEnvWith, unitVarEnv, unitVarSet)
import Clash.Debug (trace)
import Clash.Driver.Types (Binding(..))
import Clash.Primitives.Types
  (CompiledPrimMap, Primitive(..), TemplateKind(..))
import Clash.Rewrite.Combinators (allR)
import Clash.Rewrite.StrategyDSL
  ( Transformation, onAppNode, onCast, onLet, onTickNode, onTyAppNode
  , onVarNode, toTransformation)
import Clash.Rewrite.Types
  ( TransformContext(..), bindings, curFun, extra, keepCasts, tcCache
  , topEntities
  , inlineConstantLimit, inlineFunctionLimit, inlineLimit
  , inlineWFCacheLimit, primitives)
import Clash.Rewrite.Util
  ( changed, inlineBinders, inlineOrLiftBinders, isJoinPointIn
  , isRepresentationPreservingCast, isUntranslatable, isUntranslatableType
  , isVoidWrapper, mkFunction, mkTmBinderFor, zoomExtra)
import Clash.Rewrite.WorkFree (isWorkFreeIsh)
import Clash.Normalize.Types
  (NormRewrite, NormalizeSession, specialisationCache)
import Clash.Normalize.Util
  ( addNewInline, alreadyInlined, isRecursiveBndr, mkInlineTick
  , normalizeTopLvlBndr, normalizeWorkFreeApp, originReachableFrom
  , recordBinderOrigin)
import Clash.Unique (Unique)
import Clash.Util (curLoc)
import qualified Clash.Util.Interpolate as I

{- [Note] join points and void wrappers
Join points are functions that only occur in tail-call positions within an
expression, and only when they occur in a tail-call position more than once.
Normally bindNonRep binds/inlines all non-recursive local functions. However,
doing so for join points would significantly increase compilation time, so we
avoid it. The only exception to this rule are so-called void wrappers. Void
wrappers are functions of the form:
> \(w :: Void) -> f a b c
i.e. a wrapper around the function 'f' where the argument 'w' is not used. We
do bind/line these join-points because these void-wrappers interfere with the
'disjoint expression consolidation' (DEC) and 'common sub-expression elimination'
(CSE) transformation, sometimes resulting in circuits that are twice as big
as they'd need to be.
-}

-- | Inline let-bindings when the RHS is either a local variable reference or
-- is constant (except clock or reset generators)
--
-- Inlining a local variable reference loses the name of its binder, even when
-- the user wrote it. For example, in @let b = a in ...@, where the user named
-- both @a@ and @b@, only @a@ ends up in the HDL. The same goes for a parameter
-- of an inlined function whose argument is a variable named by the user. We'd
-- like to keep such aliases, so that the HDL shows both names, e.g.
-- @assign b = a;@. However, keeping them would probably break constant
-- propagation, such as for the reset values of registers.
bindConstantVar :: Transformation
bindConstantVar =
  toTransformation "bindConstantVar" (onLet 'bindConstantVarWorker)

-- | The 'Let' handler of 'bindConstantVar'.
bindConstantVarWorker
  :: HasCallStack
  => TransformContext -> Term -> Bind Term -> Term -> NormalizeSession Term
bindConstantVarWorker ctx node bind body = do
  keep <- Lens.view keepCasts
  let
    renames = case bind of
      Term.Rec xes
        | keep -> userAliasRenames xes `unionVarEnv` resultAliasRenames xes body
        | otherwise -> userAliasRenames xes
      _ -> emptyVarEnv
  if nullVarEnv renames then
    inlineBinders test ctx node bind body
  else do
    -- See 'userAliasRenames' and 'resultAliasRenames'
    let node1 = renameIds renames node
    case node1 of
      Let bind1 body1 -> changed =<< inlineBinders test ctx node1 bind1 body1
      _ -> error "bindConstantVar: renaming changed the shape of a let-expression"
  where
    TransformContext _ ctxFrames = ctx
    -- Variables bound by let-expressions enclosing this one
    enclosingLetBound = mkVarSet $ concat
      [ ids
      | frame <- ctxFrames
      , ids <- case frame of
          LetBinding _ siblings -> [siblings]
          LetBody bs -> [map fst bs]
          _ -> []
      ]

    test _ (i,stripTicks -> e) = case isLocalVar e of
      -- Don't inline `let x = x in x`, it throws  us in an infinite loop
      True
        -- Don't inline a user-named alias of a compiler-named variable bound
        -- by an enclosing let-expression just yet: once 'flattenLet' has
        -- merged the let-expressions, 'userAliasRenames' can give the variable
        -- the user's name.
        | Var v <- e
        , nameSort (varName i) == User
        , nameSort (varName v) /= User
        , v `elemVarSet` enclosingLetBound
        -> return False
        | otherwise -> return (i `notElemFreeVars` e)
      -- A cast of a local variable is an alias too. Don't inline it into the
      -- body of the let-expression: 'topLet' would bind it again.
      _ | isLocalVarCast e
        -> do
          keep <- Lens.view keepCasts
          return (keep && i `notElemFreeVars` e && stripTicks body /= Var i)
      _    -> do
        (fn,_) <- Lens.use curFun
        -- Don't inline globally recursive calls, it prevents the
        -- recToLetRec transformation from transforming global recursion to
        -- local recursion.
        -- See https://github.com/clash-lang/clash-compiler/issues/2839
        if e == Var fn then return False else do
          tcm <- Lens.view tcCache
          -- Don't inline things that perform work, it increases the circuit
          -- size.
          case isWorkFreeIsh tcm e of
            True -> Lens.view inlineConstantLimit >>= \case
              0 -> return True
              n -> return (termSizeSmallerThan (n + 1) e)
            _ -> return False
{-# SCC bindConstantVarWorker #-}

-- | When 'bindConstantVar' inlines a user-named alias of a variable made up by
-- the compiler, e.g. @dSCL@ in:
--
-- > letrec
-- >   c$s_dSCL = register# ...
-- >   dSCL = c$s_dSCL
-- > in ...
--
-- the user's name would be lost. Instead, rename the variable to the user's
-- name first, so that we end up with:
--
-- > letrec
-- >   dSCL = register# ...
-- > in ...
--
-- We only rename variables bound in the same let-expression, as those are the
-- only binding sites we can see. When a variable has multiple user-named
-- aliases, the first one determines its name.
userAliasRenames :: [(Id, Term)] -> VarEnv Id
userAliasRenames xes =
  -- 'foldr', so that the first alias is inserted last and wins
  List.foldr (uncurry extendVarEnv) emptyVarEnv
  [ (v, v {varName = (varName v) {nameOcc = nameOcc (varName u), nameSort = User}})
  | (u, stripTicks -> Var v) <- xes
  , u /= v
  , nameSort (varName u) == User
  , nameSort (varName v) /= User
  , v `elemVarSet` bound
  ]
 where
  bound = mkVarSet (map fst xes)

-- | The result of a let-expression can be a compiler-named alias of a cast of
-- a user-named variable, e.g. @result@ in:
--
-- > letrec
-- >   acc = register# ...
-- >   result = acc ▷ ...
-- > in result
--
-- 'bindConstantVar' does not inline such an alias, so give it the user's
-- name: it is the name the result would have had without the cast.
resultAliasRenames :: [(Id, Term)] -> Term -> VarEnv Id
resultAliasRenames xes (stripTicks -> Var u)
  | nameSort (varName u) /= User
  , Just e <- List.lookup u xes
  , Var v <- stripCastsAndTicks e
  , u /= v
  , nameSort (varName v) == User
  , v `elem` map fst xes
  = unitVarEnv u (u {varName = (varName u) {nameOcc = nameOcc (varName v), nameSort = User}})
resultAliasRenames _ _ = emptyVarEnv

-- | Mark to track progress of 'reduceBindersCleanup'
data Mark = Temp | Done | Rec

-- | Used (transitively) by 'inlineCleanup' inline to-inline let-binders into
-- the other to-inline let-binders.
reduceBindersCleanup
  :: HasCallStack
  => InScopeSet
  -- ^ Current InScopeSet
  -> VarEnv ((Id,Term),VarEnv Int)
  -- ^ Original let-binders with their free variables (+ #occurrences)
  -> (Maybe Subst,VarEnv Int,VarEnv ((Id,Term),VarEnv Int,Mark))
  -- ^ Accumulated:
  --
  -- 1. (Maybe) the build up substitution so far
  -- 2. The free variables of the range of the substitution
  -- 3. Processed let-binders with their free variables and a tag to mark
  --    the progress:
  --    * Temp: Will eventually form a recursive cycle
  --    * Done: Processed, non-recursive
  --    * Rec:  Processed, recursive
  -> Unique
  -- ^ The unique of the let-binding that we want to simplify
  -> Int
  -- ^ Ignore, artifact of 'foldlWithUniqueVarEnv'
  -> (Maybe Subst,VarEnv Int,VarEnv ((Id,Term),VarEnv Int,Mark))
  -- ^ Same as the third argument
reduceBindersCleanup isN origInl (!substM,!substFVs,!doneInl) u _ =
  case lookupVarEnvDirectly u doneInl of
    Nothing -> case lookupVarEnvDirectly u origInl of
      Nothing ->
        -- let-binding not found, cannot extend the substitution
        if elemUniqInScopeSet u isN then
          (substM,substFVs,doneInl)
        else
          error [I.i|
            Internal error: 'reduceBindersCleanup' encountered a variable
            reference that was neither in 'doneInl', 'origInl', or in the
            transformation's in scope set. Unique was: '#{u}'.
          |]
      Just ((v,e),eFVs) ->
        -- Simplify the transitive dependencies
        let (sM,substFVsE,doneInl1) =
              foldlWithUniqueVarEnv'
                (reduceBindersCleanup isN origInl)
                ( Nothing
                -- It's okay/needed to over-approximate the free variables of
                -- the range of the new substitution by including the free
                -- variables of the original let-binder, because this set of
                -- free variables is only used to check whether let-binding will
                -- become self-recursive after applying the substitution.
                --
                -- That is, it was already self-recursive, or becomes
                -- self-recursive after applying the substitution because it was
                -- part of a recursive group. And we do not want to inline
                -- recursive binders.
                , eFVs
                -- Temporarily extend the processing environment with the
                -- let-binding so we don't end up in a loop in case there is a
                -- recursive group.
                , extendVarEnv v ((v,e),eFVs,Temp) doneInl)
                eFVs

            e1 = maybeSubstTm "reduceBindersCleanup" sM e
        in  if v `elemVarEnv` substFVsE then
              -- We cannot inline recursive let-bindings, so we do not extend
              -- the substitution environment.
              ( substM
              , substFVs
              -- And we explicitly mark the let-binding as recursive in the
              -- processing environment. So that it will be kept around at the
              -- end of 'inlineCleanup'
              , extendVarEnv v ((v,e1),substFVsE,Rec) doneInl1
              )
            else
              -- Extend the substitution
              ( Just (extendIdSubst (Maybe.fromMaybe (mkSubst isN) substM) v e1)
              , unionVarEnv substFVsE substFVs
              -- Mark the let-binding a fully "reduced", so we don't repeat
              -- this process when we encounter it again.
              , extendVarEnv v ((v,e1),substFVsE,Done) doneInl1
              )
    -- It's already been processed, just extend the substitution environment
    Just ((v,e),eFVs,Done) ->
      ( Just (extendIdSubst (Maybe.fromMaybe (mkSubst isN) substM) v e)
      , unionVarEnv eFVs substFVs
      , doneInl
      )

    -- It's either recursive (Rec), or part of a recursive group (Temp) where we
    -- originally entered a different part of the cycle. Regardless, we do not
    -- extend the substitution environment.
    Just _ ->
      ( substM
      , substFVs
      , doneInl
      )
{-# SCC reduceBindersCleanup #-}

-- | Used by 'inlineCleanup' to inline binders that we want to inline into the
-- binders that we want to keep.
inlineBndrsCleanup
  :: HasCallStack
  => InScopeSet
  -- ^ Current InScopeSet
  -> VarEnv ((Id,Term),VarEnv Int)
  -- ^ Original let-binders with their free variables (+ #occurrences), that we
  -- want to inline
  -> VarEnv ((Id,Term),VarEnv Int,Mark)
  -- ^ Processed let-binders with their free variables and a tag to mark the
  -- progress:
  --   * Temp: Will eventually form a recursive cycle
  --   * Done: Processed, non-recursive
  --   * Rec:  Processed, recursive
  -> [((Id,Term),VarEnv Int)]
  -- ^ The let-binders with their free variables (+ #occurrences), that we want
  -- to keep
  -> [(Id,Term)]
inlineBndrsCleanup isN origInl = go
 where
  go doneInl [] =
    -- If some of the let-binders that we wanted to inline turn out to be
    -- recursive, then we have to keep those around as well, as we weren't able
    -- to inline them. Furthermore, for every recursive binder there might still
    -- be non-inlined variables left, see #1337.
    flip map [ (ve, eFvs) | (ve,eFvs,Rec) <- eltsVarEnv doneInl ] $ \((v, e), eFvs) ->
      let
        (substM, _, _) = foldlWithUniqueVarEnv'
                           (reduceBindersCleanup isN emptyVarEnv)
                           (Nothing, emptyVarEnv, doneInl)
                           eFvs
      in (v, maybeSubstTm "inlineBndrsCleanup_0" substM e)
  go !doneInl_0 (((v,e),eFVs):il) =
    let (sM,_,doneInl_1) = foldlWithUniqueVarEnv'
                            (reduceBindersCleanup isN origInl)
                            (Nothing, emptyVarEnv, doneInl_0)
                            eFVs
        e1 = maybeSubstTm "inlineBndrsCleanup_1" sM e
    in  (v,e1):go doneInl_1 il
{-# SCC inlineBndrsCleanup #-}

-- | Only inline casts that just contain a 'Var', because these are guaranteed work-free.
-- These are the result of the 'splitCastWork' transformation.
inlineCast :: Transformation
inlineCast = toTransformation "inlineCast" (onLet 'inlineCastWorker)

-- | The 'Let' handler of 'inlineCast'.
inlineCastWorker
  :: HasCallStack
  => TransformContext -> Term -> Bind Term -> Term -> NormalizeSession Term
inlineCastWorker = inlineBinders test
  where
    test _ (_, (Cast (stripTicks -> Var {}) _ _)) = return True
    test _ _ = return False
{-# SCC inlineCastWorker #-}

-- | Given a function in the desired normal form, inline all the following
-- let-bindings:
--
-- Let-bindings with an internal name that is only used once, where it binds:
--   * a primitive that will be translated to an HDL expression (as opposed to
--     a HDL declaration)
--   * a projection case-expression (1 alternative)
--   * a data constructor
--   * I/O actions
inlineCleanup :: Transformation
inlineCleanup = toTransformation "inlineCleanup" (onLet 'inlineCleanupWorker)

-- | The 'Let' handler of 'inlineCleanup'.
inlineCleanupWorker
  :: HasCallStack
  => TransformContext -> Term -> Bind Term -> Term -> NormalizeSession Term
inlineCleanupWorker (TransformContext is0 _) node (bindToList -> binds) body = do
  prims <- Lens.view primitives
  keep <- Lens.view keepCasts
  -- For all let-bindings, count the number of times they are referenced.
  -- We only inline let-bindings which are referenced only once, otherwise
  -- we would lose sharing.
  let is1       = extendInScopeSetList is0 (map fst binds)
      bindsFvs  = map (\(v,e) -> (v,((v,e),countFreeOccurances e))) binds
      allOccs   = List.foldl' (unionVarEnvWith (+)) emptyVarEnv
                $ map (snd.snd) bindsFvs
      bodyFVs   = Lens.foldMapOf freeLocalIds unitVarSet body
      -- A cast doesn't change whether the expression it wraps is worth
      -- inlining
      stripCasts = if keep then stripCastsAndTicks else id
      (il,keepBinds) =
        List.partition (isInteresting stripCasts allOccs prims bodyFVs) bindsFvs
      keep'     = inlineBndrsCleanup is1 (mkVarEnv il) emptyVarEnv
                $ map snd keepBinds

  if | null il -> return node
     | null keep' -> changed body
     | otherwise -> changed (Letrec keep' body)
  where
    -- Determine whether a let-binding is interesting to inline
    isInteresting
      :: (Term -> Term)
      -> VarEnv Int
      -> CompiledPrimMap
      -> VarSet
      -> (Id,((Id, Term), VarEnv Int))
      -> Bool
    isInteresting stripCasts allOccs prims bodyFVs (id_,((_,(fst.collectArgs.stripCasts) -> tm),_))
      -- Try to keep user defined names, but inline names generated by GHC or
      -- Clash. For example, if a user were to write:
      --
      --    x = 2 * y
      --
      -- Even if 'x' is only used once, we'd like to keep it around to produce
      -- more readable HDL. In contrast, if a user were to write:
      --
      --    let x = f (2 * y)
      --
      -- ANF would transform that to:
      --
      --    let x = f f_arg; f_arg = 2 * y
      --
      -- In that case, there's no harm in inlining f_arg.
      | nameSort (varName id_) /= User
      , id_ `notElemVarSet` bodyFVs
      = case tm of
          Prim pInfo
            | let nm = primName pInfo
            , Just (extractPrim -> Just p@(BlackBox {})) <- HashMap.lookup nm prims
            , TExpr <- kind p
            , Just occ <- lookupVarEnv id_ allOccs
            , occ < 2
            -> True
            | otherwise
            -> primName pInfo `elem` ["Clash.Explicit.SimIO.bindSimIO#"]
          -- Projections out of a (cast of a) variable are work-free, so
          -- duplicating them is fine. Other subjects might do work, e.g.
          -- instantiate a component, so only inline those if they are used
          -- once.
          Case (stripTicks . stripCasts . stripTicks -> Var _) _ [_] -> True
          Case _ _ [_]
            | Just occ <- lookupVarEnv id_ allOccs
            , occ < 2
            -> True
          Data _ -> True
          Case _ aTy (_:_:_)
            | TyConApp nm _ <- tyView aTy
            , nameOcc nm == Text.showt ''SimIO.SimIO
            -> True
          _ -> False
      | id_ `notElemVarSet` bodyFVs
      = case tm of
          Prim pInfo
            | primName pInfo `elem`
                        [ Text.showt 'SimIO.openFile
                        , Text.showt 'SimIO.getChar
                        , Text.showt 'SimIO.isEOF
                        ]
            , Just occ <- lookupVarEnv id_ allOccs
            , occ < 2
            -> True
            | otherwise
            -> primName pInfo `elem` ["Clash.Explicit.SimIO.bindSimIO#"]
          Case _ _ [(DataPat dcE _ _,_)]
            -> let nm = (nameOcc (dcName dcE))
               in -- Inlines WW projection that exposes internals of the BitVector types
                  nm == Text.showt 'BV.BV  ||
                  nm == Text.showt 'BV.Bit ||
                  -- Inlines projections out of constraint-tuples (e.g. HiddenClockReset).
                  -- The 'GHC.Classes' module hosts these on GHC <= 9.12; on
                  -- GHC >= 9.14 'base'\''s GHC.Classes re-exports them from
                  -- 'ghc-internal:GHC.Internal.Classes'.
                  "GHC.Classes" `Text.isPrefixOf` nm ||
                  "GHC.Internal.Classes" `Text.isPrefixOf` nm
          Case _ aTy (_:_:_)
            | TyConApp nm _ <- tyView aTy
            , nameOcc nm == Text.showt ''SimIO.SimIO
            -> True
          _ -> False

    isInteresting _ _ _ _ _ = False
{-# SCC inlineCleanupWorker #-}

{- [Note] relation `collapseRHSNoops` and `inlineCleanup`
The `collapseRHSNoops` transformation replaces functions/primitives that are the identity
in HDL, but not in Haskell, by `unsafeCoerce`.
`inlineCleanup` subsequently inlines these `unsafeCoerce` calls.
The end result of all of this is that we get no/fewer assignments in HDL where the RHS is
simply a variable reference. See issue #779 -}

-- | Takes a binding and collapses its term if it is a noop. Only runs at
-- synthesis boundaries (NOINLINE/OPAQUE functions) to avoid running too early
-- on functions that might be inlined later. See #3036.
collapseRHSNoops :: Transformation
collapseRHSNoops =
  toTransformation "collapseRHSNoops" (onLet 'collapseRHSNoopsWorker)

-- | The 'Let' handler of 'collapseRHSNoops'.
collapseRHSNoopsWorker
  :: HasCallStack
  => TransformContext -> Term -> Bind Term -> Term -> NormalizeSession Term
collapseRHSNoopsWorker _ letrec letBind body = do
  (curFunId, _) <- Lens.use curFun
  curBinding <- lookupVarEnv curFunId <$> Lens.use bindings
  case curBinding of
    Just binding | isNoInline (bindingSpec binding) -> do
      -- Explicitly match on Let instead of using LetRec, because we need to
      -- preserve the structure. See https://github.com/clash-lang/clash-compiler/issues/3044.
      case letBind of
        Term.Rec binds -> do
          binds1 <- mapM runCollapseNoop binds
          pure (Let (Term.Rec binds1) body)
        Term.NonRec b0 e0 -> do
          (b1, e1) <- runCollapseNoop (b0, e0)
          pure (Let (Term.NonRec b1 e1) body)
    _ -> pure letrec
  where
    runCollapseNoop orig =
      runMaybeT (collapseNoop orig) >>= Maybe.maybe (return orig) changed

    collapseNoop (iD,term0) = do
      -- The application can be cast, e.g. from a vector to a signal of it
      let (term, recast) = peelCasts term0
      (Prim info,args) <- return $ collectArgs term
      identity         <- getIdentity info $ lefts args
      collapsed        <- collapseToIdentity term identity
      return (iD,recast collapsed)

    peelCasts = \case
      Cast x from to -> let (x1, f) = peelCasts x in (x1, \y -> Cast (f y) from to)
      x -> (x, id)

    collapseToIdentity term identity = do
      tcm <- Lens.view tcCache
      let aTy = inferCoreTypeOf tcm identity
          bTy = inferCoreTypeOf tcm term
      return $ primUCo `TyApp` aTy `TyApp` bTy `App` identity

    getIdentity primInfo termArgs = do
      WorkIdentity idIdx noopIdxs <- return $ primWorkInfo primInfo
      mapM_ (getTermArg termArgs >=> isNoop >=> Monad.guard) noopIdxs
      getTermArg termArgs idIdx

    getTermArg args i = do
      Monad.guard $ i <= length args - 1
      return $ args !! i

    isNoop (Var i) = do
      binding     <- MaybeT $ lookupVarEnv i <$> Lens.use bindings
      isRecursive <- lift $ isRecursiveBndr $ bindingId binding
      Monad.guard $ not isRecursive
      isNoop $ bindingTerm binding
    isNoop (Prim PrimInfo{primWorkInfo=WorkIdentity _ []}) = return True
    isNoop (Lam x e) = isNoopApp x (collectArgs e)
    isNoop (Cast e from to) = do
      sameRepresentation <- lift (preservesRepresentation from to)
      if sameRepresentation then isNoop e else return False
    -- An instantiated type abstraction, such as a class method
    isNoop e@(TyApp {}) = case dropTypeBetas e of
      TyApp {} -> return False
      e1 -> isNoop e1
    isNoop _ = return False

    -- Function types have no HDL representation: compare their parts
    preservesRepresentation from to = do
      tcm <- Lens.view tcCache
      case (splitFunTy tcm from, splitFunTy tcm to) of
        (Just (argFrom, resFrom), Just (argTo, resTo)) ->
          (&&) <$> preservesRepresentation argFrom argTo
               <*> preservesRepresentation resFrom resTo
        _ -> isRepresentationPreservingCast from to

    -- Instantiating does not change whether a function is the identity
    dropTypeBetas (TyApp f ty) = case dropTypeBetas f of
      TyLam _ e -> e
      f1 -> TyApp f1 ty
    dropTypeBetas e = e

    -- Check whether we have a term of the form:
    --
    -- primX a (primY b (primZ c (... x ...))))
    --
    -- Where primX, primY and primZ are either:
    --
    --  1. xToBV, or
    --  2. Primitives that are the identity on their argument
    --
    -- And that the variable 'x' is used by the last primitive in the chain.
    isNoopApp x (Var y,[]) = return (x == y)
    -- A cast that preserves the representation is a no-op too, e.g. 'coerce'
    isNoopApp x (Cast e from to,[]) = do
      sameRepresentation <- lift (preservesRepresentation from to)
      Monad.guard sameRepresentation
      isNoopApp x (collectArgs e)
    isNoopApp x (Prim PrimInfo{primWorkInfo=WorkIdentity i []},args) = do
      arg <- getTermArg (lefts args) i
      isNoopApp x (collectArgs arg)
    isNoopApp x (Prim PrimInfo{primName},args)
      | primName == Text.showt 'BV.xToBV = do
      -- We don't make 'xToBV' something of 'WorkIdentity 1 []' because we don't
      -- want 'getIdentity' to replace "naked" occurances of 'xToBV' by
      -- 'unsafeCoerce#'. We don't want that since 'xToBV' has a special evaluator
      -- rule that can translate XExceptions to 'undefined# :: BitVector n'.
      arg@(App {}) <- getTermArg (lefts args) 1
      isNoopApp x (collectArgs arg)
    isNoopApp _ _ = return False
{-# SCC collapseRHSNoopsWorker #-}

-- | Inline function with a non-representable result if it's the subject
-- of a Case-decomposition. It's a custom topdown traversal that -for efficiency
-- reasons- does not explore alternative of cases whose subject triggered an
-- 'inlineNonRepWorker'.
inlineNonRep :: HasCallStack => NormRewrite
inlineNonRep ctx0 e0@(Case {}) = do
  r <- listen (inlineNonRepWorker e0)
  case r of
    (e1, Monoid.getAny -> True) ->
      return e1
    (e1, _) -> do
      -- If a term _in_ the subject triggers 'inlineNonRepWorker', inline and
      -- propagate might eliminate this case. We therefore don't explore the
      -- alternatives. Note that this makes it substantially different from a
      -- 'topdownSucR' transformation.
      let
        (subj0,typ,alts) = case e1 of
          Case s t a -> (s,t,a)
          _ -> error ("internal error, inlineNonRep triggered on a non-Case:" <>
                      showPpr e1)
        TransformContext inScope ctx1 = ctx0
        ctx2 = TransformContext inScope (CaseScrut:ctx1)

      listen (inlineNonRep ctx2 subj0) >>= \case
        (subj1, Monoid.getAny -> True) ->
          return (Case subj1 typ alts)
        (subj1, _) -> do
          let (pats, rhss0) = unzip alts
          rhss1 <- mapM (inlineNonRep ctx2) rhss0
          pure (Case subj1 typ (zip pats rhss1))

inlineNonRep ctx e =
  -- All non-case statements are simply traversed. TODO: are there other special
  -- cases like 'Case' that would warrant an optimization like ^ ?
  allR inlineNonRep ctx e
{-# SCC inlineNonRep #-}

-- | Inline function with a non-representable result if it's the subject
-- of a Case-decomposition. This worker function only tries the given term
-- (i.e., it does not traverse it).
--
-- It sets the changed flag in the NormalizeSession if it successfully inlines
-- a binder.
inlineNonRepWorker :: HasCallStack => Term -> NormalizeSession Term
inlineNonRepWorker e@(Case scrut0 altsTy alts)
  | (scrut, recast) <- peelCasts scrut0
  , (Var f, args,ticks) <- collectArgsTicks scrut
  , isGlobalId f
  = do
    tcm       <- Lens.view tcCache
    let
      scrutTy = inferCoreTypeOf tcm scrut

      -- Constraint dictionary inlining always terminates, so we ignore the
      -- usual inline safeguards.
      notClassTy = not (isClassTy tcm scrutTy)

    bodyMaybe   <- lookupVarEnv f <$> Lens.use bindings
    nonRepScrut <- isUntranslatableType False scrutTy
    case (nonRepScrut, bodyMaybe) of
      (True, Just b) ->
        inlineWithLimit "InlineNonRep" "subject" scrutTy notClassTy e f b args
          ticks (\scrutBody -> Case (recast scrutBody) altsTy alts)
      _ ->
        return e
 where
  -- The subject can be cast, e.g. to unwrap a newtype
  peelCasts = \case
    Cast x from to -> let (x1, f) = peelCasts x in (x1, \y -> Cast (f y) from to)
    x -> (x, id)

inlineNonRepWorker e = pure e
{-# SCC inlineNonRepWorker #-}

-- | Inline the global binder in a cast from a non-representable type:
--
-- @
--   (f xs) ▷ Signal dom (a -> b) ~ (a -> b)
-- @
--
-- Such casts can only be eliminated against their inverse, which lives
-- inside the body of @f@, so @f@ must be inlined. See
-- Note [Casting signals] in "Clash.GHC.GHC2Core".
inlineCastNonRep :: Transformation
inlineCastNonRep =
  toTransformation "inlineCastNonRep" (onCast 'inlineCastNonRepWorker)

-- | The 'Cast' handler of 'inlineCastNonRep'.
inlineCastNonRepWorker
  :: HasCallStack
  => TransformContext -> Term -> Term -> Type -> Type -> NormalizeSession Term
inlineCastNonRepWorker (TransformContext is0 _) e (collectArgsTicks -> (Var f, args, ticks)) from to
  | isGlobalId f
  = do
    tcm <- Lens.view tcCache
    bodyMaybe   <- lookupVarEnv f <$> Lens.use bindings
    nonRepFrom <- isUntranslatableType False from
    let
      -- A cast between two function types can be handled by the Push rule in
      -- 'appProp' (and by 'mkFunInput' for arguments of higher-order
      -- primitives); it does not require inlining. This keeps OPAQUE binders
      -- with such casts intact.
      pushable = Maybe.isJust (splitFunTy tcm from)
              && Maybe.isJust (splitFunTy tcm to)
      -- Signal casts are introduced in pairs (see Note [Casting signals] in
      -- Clash.GHC.GHC2Core), so a cancelling partner always exists and we
      -- can afford to respect OPAQUE. Other non-representable casts (e.g.
      -- involving a newtype of a function type) must inline regardless.
      signalCast = isSignalType tcm from || isSignalType tcm to
      opaque = maybe False (isNoInline . bindingSpec) bodyMaybe
      -- A cast that merely unwraps a newtype of a *function* type -- e.g.
      -- between clash-protocols' @Circuit a b@ and its underlying function
      -- type -- has no HDL significance: a cast in function position does
      -- not affect the component instantiation, and netlist generation
      -- looks through such casts. Respecting OPAQUE for such casts keeps
      -- binders with a newtype-of-function result type, like Wishbone
      -- circuits, as separate components.
      --
      -- Newtypes of *data* types (e.g. a newtype of a list) do not qualify:
      -- when their representation is untranslatable the cast must still be
      -- eliminated by inlining. Non-OPAQUE binders are still inlined
      -- regardless: leaving their casts in place changes the normalization
      -- dynamics and can prevent convergence (seen in bittide-hardware's
      -- transceiver core).
      newtypeRefl = isNewtypeHeaded tcm from
                 && isPolyFunCoreTy tcm from
                 && aeqType (normalizeType tcm from) (normalizeType tcm to)
      -- An OPAQUE binder that returns a signal of functions can't be a
      -- component by itself
      funTarget = isPolyFunCoreTy tcm to
    case (nonRepFrom && not pushable && not (opaque && ((signalCast && not funTarget) || newtypeRefl)), bodyMaybe) of
      (True, Just b)
        -- Worker/wrapper split: instead of inlining @f@'s body at every
        -- call site (which duplicates the body once per site and trips the
        -- inline limit on binders with many use sites), create a single
        -- wrapper
        --
        -- > f_cast xs = (fBody @tys xs) |> from ~ to
        --
        -- per @(f, tys, from, to)@ and rewrite the call site to
        -- @f_cast tmArgs@. The cast meets its inverse inside the wrapper
        -- during the wrapper's own normalization, sharing is preserved,
        -- and no cast remains at the call site. Wrappers are cached in the
        -- specialization cache, with the type arguments and cast endpoints
        -- encoded as a nested function type.
        --
        -- Restrictions (all fall back to plain inlining below):
        --
        -- * The type arguments must be closed.
        --
        -- * The cast target must be a non-dictionary function type: such
        --   wrappers are left alone by the inlining transformations, while
        --   e.g. a wrapper around a casted dictionary is itself work-free
        --   and would be re-inlined by inlineWorkFree, ping-ponging with
        --   this transformation.
        --
        -- * The wrapper must not close a cycle: when (the origin of) the
        --   current function is reachable from @f@'s body, the wrapper
        --   would create global *mutual* recursion -- e.g.
        --   @fib -> fib_f_cast -> fib@ -- which violates Clash's invariant
        --   that only direct self-recursion exists ('recToLetRec' and
        --   flattening cannot handle it). Reachability is compared on
        --   binder /origins/ ('originOf'): the back-reference may go
        --   through a pre-specialization clone with a different unique.
        | tyArgs <- [ty | Right ty <- args]
        , all (null . Lens.toListOf typeFreeVars) tyArgs
        , isPolyFunCoreTy tcm to
        , not (isClassTy tcm to)
        -> do
          isRec <- isRecursiveBndr f
          cyclic <- if isRec then pure True else do
            (cf,_) <- Lens.use curFun
            originReachableFrom f cf
          if cyclic then inlineNonRecursive isRec b else do
          let tmArgs = [Left tm | Left tm <- args]
              key = (f, length args, Right (foldr mkFunTy (mkFunTy from to) tyArgs))
          wrapM <- Map.lookup key <$> Lens.use (extra.specialisationCache)
          case wrapM of
            Just w ->
              changed (mkApps (mkTicks (Var w) ticks) tmArgs)
            Nothing -> do
              -- Fresh binders for the term arguments, in original order.
              let mkArgId (n :: Unique) tm =
                    mkTmBinderFor is0 tcm (mkUnsafeInternalName ("cwArg" `Text.append` Text.pack (show n)) n) tm
              argIds <- Monad.zipWithM mkArgId [0..] [tm | Left tm <- args]
              let rebuild [] _ = []
                  rebuild (Right ty:rest) is' = Right ty : rebuild rest is'
                  rebuild (Left _:rest) (i:is') = Left (Var i) : rebuild rest is'
                  rebuild (Left _:_) [] = error "inlineCastNonRep: argument mismatch"
                  fBody = mkTicks (bindingTerm b) [mkInlineTick f]
                  newBody =
                    mkAbstraction
                      (Cast (mkApps fBody (rebuild args argIds)) from to)
                      (map Left argIds)
              w <- mkFunction
                     (appendToName (varName f) "_cast")
                     (bindingLoc b)
                     (if opaque then bindingSpec b else NoUserInlinePrag)
                     newBody
              recordBinderOrigin w f
              (extra.specialisationCache) %= Map.insert key w
              changed (mkApps (mkTicks (Var w) ticks) tmArgs)
      (True, Just b) -> do
        isRec <- isRecursiveBndr f
        inlineNonRecursive isRec b
      _ ->
        return e
  where
    -- A recursive binder is only unrolled where its result is demanded, by
    -- 'inlineNonRep'. Here the recursive call in the unrolled body would be
    -- unrolled again on every pass.
    inlineNonRecursive isRec b
      | isRec = return e
      | otherwise = inlinePath b

    inlinePath b = do
      tcm <- Lens.view tcCache
      -- Constraint-dictionary inlining always terminates (dictionaries
      -- resolve to constants), so it is exempt from the inline limit. The
      -- class type can be on either side of the cast (e.g. evidence like
      -- @unpackCString# .. |> List Char ~ KnownSymbol "System"@).
      let notClassTy = not (isClassTy tcm from) && not (isClassTy tcm to)
      inlineWithLimit "InlineCastNonRep" "cast expression" from notClassTy e f b
        args ticks (\fBody -> Cast fBody from to)

inlineCastNonRepWorker _ctx e _body _fromType _toType = return e
{-# SCC inlineCastNonRepWorker #-}

-- | Inline global binder @f@ (binding @b@), applied to @args@, and put it in
-- its context with @inContext@. When @limited@ and @f@ was already inlined
-- more often than the inline limit allows, warn and return @e@ instead.
inlineWithLimit
  :: Text.Text -> Text.Text -> Type -> Bool -> Term -> Id -> Binding Term
  -> [Either Term Type] -> [TickInfo] -> (Term -> Term) -> NormalizeSession Term
inlineWithLimit trans what ty limited e f b args ticks inContext = do
  (cf,_)    <- Lens.use curFun
  isInlined <- zoomExtra (alreadyInlined f cf)
  limit     <- Lens.view inlineLimit
  if limited && Maybe.fromMaybe 0 isInlined > limit then
    trace ($(curLoc) ++ [I.i|
      #{trans}: #{showPpr (varName f)} already inlined
      #{limit} times in: #{showPpr (varName cf)}. The type of the #{what}
      is:

        #{showPpr' def{displayTypes=True\} ty}

      Function #{showPpr (varName cf)} will not reach a normal form and
      compilation might fail.

      Run with '-fclash-inline-limit=N' to increase the inline limit to N.
    |]) (return e)
  else do
    Monad.when limited (zoomExtra (addNewInline f cf))
    changed (inContext (mkApps (mkTicks (bindingTerm b) (mkInlineTick f : ticks)) args))

-- | Is the type headed by a (user) newtype constructor?
isNewtypeHeaded :: TyConMap -> Type -> Bool
isNewtypeHeaded tcm (tyView -> TyConApp tcNm _) =
  case UniqMap.lookup tcNm tcm of
    Just (AlgTyCon {algTcRhs = NewTyCon {}}) -> True
    _ -> False
isNewtypeHeaded _ _ = False

inlineOrLiftNonRep :: Transformation
inlineOrLiftNonRep =
  toTransformation "bindOrLiftNonRep" (onLet 'inlineOrLiftNonRepWorker)

-- | The 'Let' handler of 'inlineOrLiftNonRep'.
inlineOrLiftNonRepWorker
  :: HasCallStack
  => TransformContext -> Term -> Bind Term -> Term -> NormalizeSession Term
inlineOrLiftNonRepWorker ctx eLet bind body =
    inlineOrLiftBinders nonRepTest inlineTest ctx eLet bind body
  where
    bodyFreeOccs = countFreeOccurances body

    nonRepTest :: (Id, Term) -> NormalizeSession Bool
    nonRepTest (Id {varType = ty}, _) = isUntranslatableType False ty
    nonRepTest _ = return False

    inlineTest :: Term -> (Id, Term) -> Bool
    inlineTest e (id_, e') =
      -- We do __NOT__ inline:
      not $ or
        [ -- 1. recursive let-binders
          -- id_ `elemFreeVars` e' -- <= already checked in inlineOrLiftBinders
          -- 2. join points (which are not void-wrappers)
          isJoinPointIn id_ e && not (isVoidWrapper e')
          -- 3. binders that are used more than once in the body, because
          --    it makes CSE a whole lot more difficult.
          --
          -- XXX: Check whether we can extend this to the binders as well
        , maybe False (>1) (lookupVarEnv id_ bodyFreeOccs)
        ]
{-# SCC inlineOrLiftNonRepWorker #-}

-- | Inline anything of type `SimIO`: IO actions cannot be shared
inlineSimIO :: Transformation
inlineSimIO = toTransformation "bindSimIO" (onLet 'inlineSimIOWorker)

-- | The 'Let' handler of 'inlineSimIO'.
inlineSimIOWorker
  :: HasCallStack
  => TransformContext -> Term -> Bind Term -> Term -> NormalizeSession Term
inlineSimIOWorker = inlineBinders test
  where
    test _ (i,_) = case tyView (coreTypeOf i) of
      TyConApp tc _ -> return $! nameOcc tc == Text.showt ''SimIO.SimIO
      _ -> return False
{-# SCC inlineSimIOWorker #-}

-- | True when @e@, appearing at context @cc@, is an inner (partial) position
-- of a Var-headed application spine. That is, for a fully applied function call:
--
--     f a b c
--
-- this function returns 'True' for:
--
--     f
--     f a
--     f a b
--
-- This is useful for functions such as 'inlineSmall' and 'inlineWorkFree'. The
-- former doesn't really care about arguments at all, but it is still useful to
-- only run once while traversing the tree. The latter will refuse to do any work
-- for partially applied functions in the first place -- but it only finds out
-- after performing relatively expensive checks.
--
-- Note that this will also return 'True' in context of 'TickC's. That means that
-- transformations using this as a performance guard should be careful to use
-- 'collectTicks' before matching on a constructor.
isPartOfVarAppSpine :: CoreContext -> Term -> Bool
isPartOfVarAppSpine cc e = isSpineCtx cc && isSpineNode e
 where
  isSpineCtx AppFun = True
  isSpineCtx TyAppC = True
  isSpineCtx (TickC _) = True
  isSpineCtx _ = False

  isSpineNode Var {} = True
  isSpineNode App {} = True
  isSpineNode TyApp {} = True
  isSpineNode Tick {} = True
  isSpineNode _ = False

-- | Inline small functions
inlineSmall :: Transformation
inlineSmall =
  toTransformation "inlineSmall"
    (onVarNode 'inlineSmallWorker <> onAppNode 'inlineSmallWorker
      <> onTyAppNode 'inlineSmallWorker <> onTickNode 'inlineSmallWorker)

-- | The application-spine handler of 'inlineSmall'.
inlineSmallWorker :: HasCallStack => NormRewrite
inlineSmallWorker (TransformContext _ (cc:_)) e
  | isPartOfVarAppSpine cc e
  = return e

inlineSmallWorker _ e@(collectArgsTicks -> (Var f,args,ticks))
  | isLocalId f = return e
  | otherwise = do
      -- XXX: This is deeply nested to short-circuit expensive checks
      topEnts <- Lens.view topEntities
      if f `elemVarSet` topEnts
        then return e
        else do
          bndrs <- Lens.use bindings
          sizeLimit <- Lens.view inlineFunctionLimit
          case lookupVarEnv f bndrs of
            Just b
              | not (isNoInline (bindingSpec b))
              , termSizeSmallerThan sizeLimit (bindingTerm b)
              -> do
                -- Don't inline recursive expressions
                isRecBndr <- isRecursiveBndr f
                if isRecBndr
                   then return e
                   else do
                     untranslatable <- isUntranslatable True e
                     if untranslatable
                        then return e
                        else do
                          let tm = mkTicks (bindingTerm b) (mkInlineTick f : ticks)
                          changed $ mkApps tm args

            _ -> return e

inlineSmallWorker _ e = return e
{-# SCC inlineSmallWorker #-}

-- | Inline work-free functions, i.e. fully applied functions that evaluate to
-- a constant. Applications to closed arguments are normalized before they're
-- inlined, see 'normalizeWorkFreeApp'.
inlineWorkFree :: Transformation
inlineWorkFree =
  toTransformation "inlineWorkFree"
    (onVarNode 'inlineWorkFreeWorker <> onAppNode 'inlineWorkFreeWorker
      <> onTyAppNode 'inlineWorkFreeWorker <> onTickNode 'inlineWorkFreeWorker)

-- | The application-spine handler of 'inlineWorkFree'.
inlineWorkFreeWorker :: HasCallStack => NormRewrite
inlineWorkFreeWorker (TransformContext _ (cc:_)) e
  | isPartOfVarAppSpine cc e
  = return e

inlineWorkFreeWorker _ e@(collectArgsTicks -> (Var f,args@(_:_),ticks))
  | isLocalId f = return e
  | otherwise
  = do
    -- XXX: This is deeply nested to short-circuit expensive checks
    topEnts <- Lens.view topEntities
    if f `elemVarSet` topEnts
      then return e
      else do
        bndrs <- Lens.use bindings
        case lookupVarEnv f bndrs of
          Just b -> do
            tcm <- Lens.view tcCache
            let eTy = inferCoreTypeOf tcm e
            if isSignalType tcm eTy
              then return e
              else do
                untranslatable <- isUntranslatableType True eTy
                argsHaveWork <- anyM (either expressionHasWork
                                             (const (pure False)))
                                     args
                if untranslatable || argsHaveWork
                  then return e
                  else do
                    -- Don't inline recursive expressions
                    isRecBndr <- isRecursiveBndr f
                    -- Like 'normalize'', don't normalize string-valued
                    -- expressions: they can contain code that normalization
                    -- can't deal with, such as 'show' of a 'TypeRep'.
                    stringValued <- isUntranslatableType False eTy
                    if | isRecBndr -> return e
                       -- Type arguments can still mention type variables bound
                       -- in the context, which rules out caching. Note that
                       -- closedness for the term is already checked in
                      -- 'expressionHasWork'.
                       | all isClosed (rights args), not stringValued -> do
                         tm <- normalizeWorkFreeApp f b args
                         changed (mkTicks tm (mkInlineTick f : ticks))
                       | otherwise -> do
                         let tm = mkTicks (bindingTerm b) (mkInlineTick f : ticks)
                         changed $ mkApps tm args

          _ -> return e
  where
    -- an expression has work when it contains free local variables,
    -- or has a Signal type, i.e. it does not evaluate to a work-free
    -- constant. The free-variable check runs first: it is cheaper than
    -- inferring the expression's type.
    expressionHasWork e' =
      if not (isClosed e')
        then return True
        else do
          tcm <- Lens.view tcCache
          -- A signal that is cast to the type of its elements is still a
          -- signal.
          return (isSignalType tcm (inferCoreTypeOf tcm (stripCastsAndTicks e')))

inlineWorkFreeWorker _ e@(collectTicks -> (Var f, ticks))
  | isLocalId f = return e
  | otherwise = do
      topEnts <- Lens.view topEntities
      tcm <- Lens.view tcCache
      let fTy    = coreTypeOf f
          closed = not (isPolyFunCoreTy tcm fTy)
      if f `elemVarSet` topEnts || not closed || isSignalType tcm fTy
        then return e
        else do
          untranslatable <- isUntranslatableType True fTy
          if untranslatable
            then return e
            else do
              bndrs <- Lens.use bindings
              case lookupVarEnv f bndrs of
                -- Don't inline recursive expressions
                Just top -> do
                  isRecBndr <- isRecursiveBndr f
                  if isRecBndr
                     then return e
                     else do
                      let topB = bindingTerm top
                      sizeLimit <- Lens.view inlineWFCacheLimit
                      -- Like 'normalize'', don't normalize string-valued
                      -- binders
                      stringValued <- isUntranslatableType False fTy
                      -- caching only worth it from a certain size onwards, otherwise
                      -- the caching mechanism itself brings more of an overhead.
                      if stringValued || termSizeSmallerThan sizeLimit topB then
                        changed (mkTicks topB ticks)
                      else do
                        b <- normalizeTopLvlBndr False f top
                        changed (mkTicks (bindingTerm b) ticks)
                _ -> return e

inlineWorkFreeWorker _ e = return e
{-# SCC inlineWorkFreeWorker #-}
