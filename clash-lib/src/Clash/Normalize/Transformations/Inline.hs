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

import qualified Control.Lens as Lens
import qualified Control.Monad as Monad
import Control.Monad ((>=>))
import Control.Monad.Extra (anyM)
import Control.Monad.State.Strict (State)
import qualified Control.Monad.State.Strict as State
import Control.Monad.Trans.Maybe (MaybeT(..))
import Control.Monad.Writer (lift,listen)
import Data.Default (Default(..))
import Data.Either  (lefts, rights)
import qualified Data.HashMap.Lazy as HashMap
import Data.IntMap (IntMap)
import qualified Data.IntMap as IntMap
import qualified Data.List as List
import qualified Data.Maybe as Maybe
import qualified Data.Monoid as Monoid (Any(..))
import qualified Data.Text as Text
import qualified Data.Text.Extra as Text
import GHC.Stack (HasCallStack)
import GHC.BasicTypes.Extra (isNoInline)

import qualified Clash.Explicit.SimIO as SimIO
import qualified Clash.Sized.Internal.BitVector as BV (Bit(Bit), BitVector(BV), xToBV)

import Clash.Annotations.Primitive (extractPrim)
import Clash.Core.DataCon (DataCon(..))
import Clash.Core.FreeVars
  (countFreeOccurances, freeLocalIds)
import Clash.Core.HasFreeVars
import Clash.Core.HasType
import Clash.Core.Name (Name(..), NameSort(..), appendToName)
import Clash.Core.Pretty (PrettyOptions(..), showPpr, showPpr')
import Clash.Core.Subst
import qualified Clash.Core.Term as Term
import Clash.Core.Term
  ( Bind, CoreContext(..), LetBinding, Pat(..), PrimInfo(..), Term(..)
  , WorkInfo(..), bindToList, collectArgs, collectArgsTicks, collectTicks
  , mkApps , mkTicks, stripTicks)
import Clash.Core.TermInfo (isLocalVar, termSizeSmallerThan)
import Clash.Core.TyCon (TyConMap, TyConName, isNewTypeTc, tyConDataCons)
import Clash.Core.Type
  (Type, TypeView(..), isClassTy, isPolyFunCoreTy, mkTyConApp, tyView)
import Clash.Core.Util
  ( dataConInstArgTysE, isSignalType, mkInternalVar, mkSelectorCase, primUCo
  , renameIds)
import Clash.Core.Var (Id, Var(..), isGlobalId, isLocalId)
import Clash.Core.VarEnv
  ( InScopeSet, VarEnv, VarSet, elemUniqInScopeSet, elemVarEnv, elemVarSet
  , eltsVarEnv, emptyVarEnv, emptyVarSet, extendInScopeSet
  , extendInScopeSetList, extendVarEnv
  , extendVarSet, foldlWithUniqueVarEnv', lookupVarEnv, lookupVarEnvDirectly
  , mkVarEnv, mkVarSet, notElemVarSet, nullVarEnv, unionVarEnv
  , unionVarEnvWith, unitVarSet)
import qualified Clash.Data.UniqMap as UniqMap
import Clash.Debug (trace)
import Clash.Driver.Types (Binding(..))
import Clash.Primitives.Types
  (CompiledPrimMap, Primitive(..), TemplateKind(..))
import Clash.Rewrite.Combinators (allR)
import Clash.Rewrite.StrategyDSL
  ( Transformation, onAppNode, onLet, onTickNode, onTyAppNode, onVarNode
  , toTransformation)
import Clash.Rewrite.Types
  ( TransformContext(..), bindings, curFun, tcCache, topEntities
  , inlineConstantLimit, inlineFunctionLimit, inlineLimit
  , inlineWFCacheLimit, primitives, tupleTcCache, workFreeBinders)
import Clash.Rewrite.Util
  ( changed, inlineBinders, inlineOrLiftBinders, isJoinPointIn
  , isUntranslatable, isUntranslatableType, isVoidWrapper, mkTmBinderFor
  , zoomExtra)
import Clash.Rewrite.WorkFree (isConstant, isWorkFree, isWorkFreeIsh)
import Clash.Normalize.Types (NormRewrite, NormalizeSession)
import Clash.Normalize.Util
  ( addNewInline, alreadyInlined, isRecursiveBndr, mkInlineTick
  , normalizeTopLvlBndr, normalizeWorkFreeApp)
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
bindConstantVarWorker ctx node bind body
  | Term.Rec xes <- bind
  , renames <- userAliasRenames xes
  , not (nullVarEnv renames)
  = do
    -- See 'userAliasRenames'
    let node1 = renameIds renames node
    case node1 of
      Let bind1 body1 -> changed =<< inlineBinders test ctx node1 bind1 body1
      _ -> error "bindConstantVar: renaming changed the shape of a let-expression"
  | otherwise
  = inlineBinders test ctx node bind body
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

-- | How 'inlineCleanup' treats a let-binding
data CleanupInline
  = NeverInline
  | InlineWithoutCopying
  -- ^ Inline only if this does not copy the right-hand side
  | AlwaysInline
  -- ^ Inline at every use

-- | Given a function in the desired normal form, inline all the following
-- let-bindings:
--
-- Let-bindings with an internal name, where it binds:
--   * a primitive that will be translated to an HDL expression (as opposed to
--     a HDL declaration)
--   * a projection case-expression (1 alternative)
--   * a data constructor
--   * I/O actions
--
-- A let-binding that might do work is only inlined if that leaves one copy of
-- it, see 'countCopies'.
inlineCleanup :: Transformation
inlineCleanup = toTransformation "inlineCleanup" (onLet 'inlineCleanupWorker)

-- | The 'Let' handler of 'inlineCleanup'.
inlineCleanupWorker
  :: HasCallStack
  => TransformContext -> Term -> Bind Term -> Term -> NormalizeSession Term
inlineCleanupWorker (TransformContext is0 _) _node (bindToList -> binds0) body = do
  prims <- Lens.view primitives
  let bodyFVs   = Lens.foldMapOf freeLocalIds unitVarSet body
      exposed   = exposeKnownConstructors bodyFVs binds0
      binds     = Maybe.fromMaybe binds0 exposed
  bndrs <- Lens.use bindings
  -- A constructor application can hold work, which is copied along with it
  let classify (v,e) = case cleanupInline prims bodyFVs v e of
        AlwaysInline | (Data _,_) <- collectArgs e -> do
          workFree <- isWorkFree workFreeBinders bndrs e
          pure (v,if workFree then AlwaysInline else InlineWithoutCopying)
        inline -> pure (v,inline)
  classes <- mkVarEnv <$> mapM classify binds
  -- For all let-bindings, count the copies that exist after inlining. A
  -- let-binding that might do work is only inlined if there is one copy,
  -- otherwise we would lose sharing.
  let is1       = extendInScopeSetList is0 (map fst binds)
      bindsFvs  = map (\(v,e) -> (v,((v,e),countFreeOccurances e))) binds
      copies    = countCopies classes (map (\(v,(_,fvs)) -> (v,fvs)) bindsFvs)
      isInlined (v,_) = case lookupVarEnv v classes of
        Just AlwaysInline -> True
        Just InlineWithoutCopying -> maybe False (< 2) (lookupVarEnv v copies)
        _ -> False
      (il,keep) = List.partition isInlined bindsFvs
      keep'     = inlineBndrsCleanup is1 (mkVarEnv il) emptyVarEnv
                $ map snd keep

  if | null il, Maybe.isJust exposed -> changed (Letrec binds body)
     | null il -> return  (Letrec binds body)
     | null keep' -> changed body
     | otherwise -> changed (Letrec keep' body)
  where
    -- Determine whether, and on which condition, a let-binding is inlined
    cleanupInline
      :: CompiledPrimMap
      -> VarSet
      -> Id
      -> Term
      -> CleanupInline
    cleanupInline prims bodyFVs id_ ((fst.collectArgs) -> tm)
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
            | primName pInfo == "Clash.Explicit.SimIO.bindSimIO#"
            -> AlwaysInline
            | let nm = primName pInfo
            , Just (extractPrim -> Just p@(BlackBox {})) <- HashMap.lookup nm prims
            , TExpr <- kind p
            -> InlineWithoutCopying
          -- Projections out of a variable are work-free, so duplicating them
          -- is fine. Other subjects might do work, e.g. instantiate a
          -- component, so only inline those if that does not copy them.
          Case (stripTicks -> Var _) _ [_] -> AlwaysInline
          Case _ _ [_] -> InlineWithoutCopying
          Data _ -> AlwaysInline
          Case _ aTy (_:_:_)
            | TyConApp nm _ <- tyView aTy
            , nameOcc nm == Text.showt ''SimIO.SimIO
            -> AlwaysInline
          _ -> NeverInline
      | id_ `notElemVarSet` bodyFVs
      = case tm of
          Prim pInfo
            | primName pInfo == "Clash.Explicit.SimIO.bindSimIO#"
            -> AlwaysInline
            | primName pInfo `elem`
                        [ Text.showt 'SimIO.openFile
                        , Text.showt 'SimIO.getChar
                        , Text.showt 'SimIO.isEOF
                        ]
            -> InlineWithoutCopying
          Case _ _ [(DataPat dcE _ _,_)]
            | let nm = (nameOcc (dcName dcE))
            , -- Inlines WW projection that exposes internals of the BitVector types
              nm == Text.showt 'BV.BV  ||
              nm == Text.showt 'BV.Bit ||
              -- Inlines projections out of constraint-tuples (e.g. HiddenClockReset).
              -- The 'GHC.Classes' module hosts these on GHC <= 9.12; on
              -- GHC >= 9.14 'base'\''s GHC.Classes re-exports them from
              -- 'ghc-internal:GHC.Internal.Classes'.
              "GHC.Classes" `Text.isPrefixOf` nm ||
              "GHC.Internal.Classes" `Text.isPrefixOf` nm
            -> AlwaysInline
          Case _ aTy (_:_:_)
            | TyConApp nm _ <- tyView aTy
            , nameOcc nm == Text.showt ''SimIO.SimIO
            -> AlwaysInline
          _ -> NeverInline

    cleanupInline _ _ _ _ = NeverInline
{-# SCC inlineCleanupWorker #-}

-- | Give a case-expression on a variable that is bound to a constructor
-- application that application as its subject, so that 'caseCon' can reduce
-- it:
--
-- > r = (x, y)
-- > p = case r of (a, _) -> a   -- becomes: p = case (x, y) of (a, _) -> a
--
-- Inlining @r@ at all its uses reduces the case-expression too, but that also
-- copies everything that is inlined into @r@. Here only variables and
-- constants are copied.
--
-- Returns 'Nothing' if there is no such case-expression.
exposeKnownConstructors
  :: VarSet
  -- ^ Free variables of the body of the let-expression
  -> [LetBinding]
  -> Maybe [LetBinding]
exposeKnownConstructors bodyFVs binds
  | any Maybe.isJust exposed
  = Just (zipWith (\(v, e) e1 -> (v, Maybe.fromMaybe e e1)) binds exposed)
  | otherwise
  = Nothing
 where
  exposed = map (expose . snd) binds

  -- The constructor applications that 'inlineCleanup' inlines, as far as they
  -- are applied to variables and constants only
  constructors = mkVarEnv
    [ (v, e)
    | (v, e) <- binds
    , nameSort (varName v) /= User
    , v `notElemVarSet` bodyFVs
    , (Data _, args) <- [collectArgs e]
    , all (either (isAtom . stripTicks) (const True)) args
    ]

  isAtom e = isLocalVar e || isConstant e

  expose = \case
    Tick t e -> Tick t <$> expose e
    Case (collectTicks -> (Var r, ticks)) ty alts
      | Just constructor <- lookupVarEnv r constructors
      -> Just (Case (mkTicks constructor ticks) ty alts)
    _ -> Nothing

-- | For every let-binder that is used, the number of copies of its right-hand
-- side that exist after 'inlineCleanup', capped at 2. A let-binder that is
-- used once, by a let-binder that is inlined at two uses, has two copies.
countCopies
  :: VarEnv CleanupInline
  -- ^ How every let-binder is treated
  -> [(Id, VarEnv Int)]
  -- ^ Every let-binder with the free variables of its right-hand side, and
  -- how often each of them occurs in it
  -> VarEnv Int
countCopies classes binds =
  State.execState (mapM_ (go emptyVarSet . fst) binds) emptyVarEnv
 where
  -- The let-binders that use a variable, and how often they do
  users :: VarEnv [(Id, Int)]
  users = List.foldl'
    (\acc (user, fvs) ->
        foldlWithUniqueVarEnv'
          (\acc1 v n -> UniqMap.insertWith (<>) v [(user, n)] acc1) acc fvs)
    emptyVarEnv binds

  go :: VarSet -> Id -> State (VarEnv Int) (Maybe Int)
  go visiting v
    -- A cycle of let-binders that are inlined into each other. Count it as
    -- copied, so that nothing is inlined on its account.
    | v `elemVarSet` visiting = pure (Just 2)
    | Just usedBy <- lookupVarEnv v users = do
        done <- State.gets (lookupVarEnv v)
        case done of
          Just n -> pure (Just n)
          Nothing -> do
            ns <- mapM (copiesIn (extendVarSet visiting v)) usedBy
            let n = min 2 (sum ns)
            State.modify (extendVarEnv v n)
            pure (Just n)
    | otherwise = pure Nothing

  -- The copies of a variable that one of its users accounts for
  copiesIn visiting (user, occurrences) =
    (occurrences *) <$> case lookupVarEnv user classes of
      -- Inlined, or dropped if nothing uses it
      Just AlwaysInline -> Maybe.fromMaybe 0 <$> go visiting user
      Just InlineWithoutCopying -> go visiting user >>= \case
        Just n | n < 2 -> pure n
        _ -> pure 1
      _ -> pure 1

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

    collapseNoop (iD,term) = do
      (Prim info,args) <- return $ collectArgs term
      identity         <- getIdentity info $ lefts args
      collapsed        <- collapseToIdentity iD identity
      return (iD,collapsed)

    collapseToIdentity iD identity = do
      tcm <- Lens.view tcCache
      let aTy = inferCoreTypeOf tcm identity
          bTy = coreTypeOf iD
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
    isNoop _ = return False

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
inlineNonRepWorker e@(Case scrut altsTy alts)
  | (Var f, args,ticks) <- collectArgsTicks scrut
  , isGlobalId f
  = do
    (cf,_)    <- Lens.use curFun
    isInlined <- zoomExtra (alreadyInlined f cf)
    limit     <- Lens.view inlineLimit
    tcm       <- Lens.view tcCache
    let
      scrutTy = inferCoreTypeOf tcm scrut

      -- Constraint dictionary inlining always terminates, so we ignore the
      -- usual inline safeguards.
      notClassTy = not (isClassTy tcm scrutTy)
      overLimit = notClassTy && (Maybe.fromMaybe 0 isInlined) > limit


    bodyMaybe   <- lookupVarEnv f <$> Lens.use bindings
    nonRepScrut <- isUntranslatableType False scrutTy
    case (nonRepScrut, bodyMaybe) of
      (True, Just b) -> do
        if overLimit then
          trace ($(curLoc) ++ [I.i|
            InlineNonRep: #{showPpr (varName f)} already inlined
            #{limit} times in: #{showPpr (varName cf)}. The type of the subject
            is:

              #{showPpr' def{displayTypes=True\} scrutTy}

            Function #{showPpr (varName cf)} will not reach a normal form and
            compilation might fail.

            Run with '-fclash-inline-limit=N' to increase the inline limit to N.
          |]) (return e)
        else do
          Monad.when notClassTy (zoomExtra (addNewInline f cf))

          let scrutBody0 = mkTicks (bindingTerm b) (mkInlineTick f : ticks)
          let scrutBody1 = mkApps scrutBody0 args

          changed $ Case scrutBody1 altsTy alts
      _ ->
        return e

inlineNonRepWorker e = pure e
{-# SCC inlineNonRepWorker #-}

inlineOrLiftNonRep :: Transformation
inlineOrLiftNonRep =
  toTransformation "bindOrLiftNonRep" (onLet 'inlineOrLiftNonRepWorker)

-- | The 'Let' handler of 'inlineOrLiftNonRep'.
inlineOrLiftNonRepWorker
  :: HasCallStack
  => TransformContext -> Term -> Bind Term -> Term -> NormalizeSession Term
inlineOrLiftNonRepWorker ctx@(TransformContext is0 _) eLet bind body = do
  -- PROTOTYPE: see 'splitRepresentable'
  splits <- mapM splitRepresentable bndrs
  if any Maybe.isJust splits then
    let bndrs1 = concat (zipWith (\b -> maybe [b] (\(n, _, _) -> n)) bndrs splits)
        -- A split binder is a constructor application now, which is
        -- substituted at all its uses. The binders of its non-representable
        -- fields are lifted, so that a copy of @x@ does not contain a copy of
        -- its right-hand side. Fields that have to become a literal are
        -- substituted instead.
        fieldBndrs = mkVarSet (concatMap (maybe [] (\(_, l, _) -> l)) splits)
        splitBndrs = mkVarSet
          ([fst b | (b, Just _) <- zip bndrs splits]
            <> concatMap (maybe [] (\(_, _, i) -> i)) splits)
        inlineTest1 e b
          | fst b `elemVarSet` fieldBndrs = False
          | fst b `elemVarSet` splitBndrs = True
          | otherwise = inlineTest e b
     in inlineOrLiftBinders nonRepTest inlineTest1 ctx
          (Letrec bndrs1 body) (Term.Rec bndrs1) body
  else
    inlineOrLiftBinders nonRepTest inlineTest ctx eLet bind body
  where
    bndrs = bindToList bind
    is1 = extendInScopeSetList is0 (map fst bndrs)
    bodyFreeOccs = countFreeOccurances body

    -- Occurrences in the body and in the right-hand sides of all binders
    allFreeOccs =
      List.foldl' (unionVarEnvWith (+)) bodyFreeOccs
        (map (countFreeOccurances . snd) bndrs)

    -- PROTOTYPE. A non-representable binder that is used more than once is
    -- either lifted and then inlined at every use, or inlined directly. Both
    -- copy its right-hand side. When the binder is a product with
    -- representable fields, e.g.
    --
    -- > x :: (String, Signal dom a, Signal dom b)
    -- > x = rhs
    --
    -- we first move those fields to a binder of their own, which is
    -- representable and therefore stays shared:
    --
    -- > x_rep    = case rhs of (_, a, b) -> (a, b)
    -- > x_nonrep = case rhs of (n, _, _) -> n
    -- > x        = (x_nonrep, fst x_rep, snd x_rep)
    --
    -- Copies of @x@ are then cheap, and only uses of @x_nonrep@ get a copy
    -- of @rhs@. Fields that are such products themselves are split too, so
    -- that @x_rep@ holds every representable part of @x@.
    splitRepresentable
      :: (Id, Term) -> NormalizeSession (Maybe ([(Id, Term)], [Id], [Id]))
    splitRepresentable b@(x, rhs) = runMaybeT $ do
          let xTy = coreTypeOf x
          TyConApp _ _ <- pure (tyView xTy)
          -- Cheap and cached, and it rejects nearly all binders
          Monad.guard =<< lift (nonRepTest b)
          Monad.guard (maybe False (> 1) (lookupVarEnv x allFreeOccs))
          shape@(Product _ dc _ fields) <- lift (fieldShape is1 maxDepth xTy)
          bs <- Lens.use bindings
          Monad.guard . not =<< lift (isWorkFree workFreeBinders bs rhs)
          tcm <- Lens.view tcCache
          tupTcm <- Lens.view tupleTcCache
          ps <- lift (mapM (mkInternalVar is1 "field" . shapeType) fields)
          let leaves = fieldLeaves shape
              select = Monad.foldM
                (\t j -> mkSelectorCase "splitRepresentable" is1 tcm t 1 j)
          -- The representable parts, selected from one match on @rhs@
          repParts <- lift $ sequence
            [ (,) ty <$> select (Var (ps List.!! i)) rest
            | (i : rest, True, ty) <- leaves ]
          let nReps = length repParts
          (sTy, sTup) <- MaybeT (pure (mkTuple tcm tupTcm repParts))
          let sRhs = Case rhs sTy [(DataPat dc [] ps, sTup)]
          s <- lift (mkTmBinderFor is1 tcm (appendToName (varName x) "_rep") sRhs)
          let is2 = extendInScopeSet is1 s
          sels <- lift $ Monad.forM [0 .. nReps - 1] $ \n ->
            if nReps == 1 then
              pure (Var s)
            else
              mkSelectorCase "splitRepresentable" is2 tcm (Var s) 1 n
          -- The non-representable parts each get a binder of their own
          nonReps <- lift $ sequence
            [ do fRhs <- select rhs path
                 f <- mkTmBinderFor is2 tcm (appendToName (varName x) "_nonrep") fRhs
                 -- A part that is only non-representable because it holds a
                 -- string has to become a literal where a primitive uses it.
                 -- Nothing inlines a lifted binder there, so substitute it.
                 isLiteralLike <- not <$> isUntranslatableType True ty
                 pure ((f, fRhs), isLiteralLike && not (x `elemFreeVars` rhs))
            | (path, False, ty) <- leaves ]
          let (_, xRhs) = rebuildProduct sels (map (Var . fst . fst) nonReps) shape
          pure
            ( (s, sRhs) : map fst nonReps <> [(x, xRhs)]
            , [f | ((f, _), False) <- nonReps]
            , [f | ((f, _), True) <- nonReps] )

    -- Nested products are split up to this depth
    maxDepth = 4 :: Int

    mkTuple :: TyConMap -> IntMap TyConName -> [(Type, Term)] -> Maybe (Type, Term)
    mkTuple _ _ [] = Nothing
    mkTuple _ _ [arg] = Just arg
    mkTuple tcm tupTcm args = do
      tupTcNm <- IntMap.lookup (length args) tupTcm
      tupTc <- UniqMap.lookup tupTcNm tcm
      tupDc <- Maybe.listToMaybe (tyConDataCons tupTc)
      let (tys, tms) = unzip args
      pure (mkTyConApp tupTcNm tys, mkApps (Data tupDc) (map Right tys <> map Left tms))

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

-- | PROTOTYPE. How a type decomposes into representable and non-representable
-- parts. Only products that have both are decomposed.
data FieldShape
  = RepLeaf Type
  | NonRepLeaf Type
  | Product Type DataCon [Type] [FieldShape]
  -- ^ Type, its only constructor, the type arguments, and the fields

shapeType :: FieldShape -> Type
shapeType = \case
  RepLeaf ty -> ty
  NonRepLeaf ty -> ty
  Product ty _ _ _ -> ty

fieldShape :: InScopeSet -> Int -> Type -> NormalizeSession FieldShape
fieldShape is0 depth ty = do
  nonRep <- isUntranslatableType False ty
  tcm <- Lens.view tcCache
  if not nonRep then pure (RepLeaf ty) else
    case productFields tcm of
      Just (dc, tyArgs, fieldTys) | depth > 0 -> do
        fields <- mapM (fieldShape is0 (depth - 1)) fieldTys
        -- Some parts to share, and some that make the type
        -- non-representable. Without the latter the type is not
        -- representable for another reason, e.g. an invalid size.
        pure $
          if any hasRep fields && any hasNonRep fields
          then Product ty dc tyArgs fields
          else NonRepLeaf ty
      _ -> pure (NonRepLeaf ty)
 where
  productFields tcm = do
    TyConApp tcNm tyArgs <- Just (tyView ty)
    Monad.guard (not (isClassTy tcm ty))
    tc <- UniqMap.lookup tcNm tcm
    Monad.guard (not (isNewTypeTc tc))
    [dc] <- Just (tyConDataCons tc)
    Monad.guard (null (dcExtTyVars dc))
    fieldTys <- dataConInstArgTysE is0 tcm dc tyArgs
    Monad.guard (not (any isEqualityTy fieldTys))
    pure (dc, tyArgs, fieldTys)

  isEqualityTy fieldTy = case tyView fieldTy of
    TyConApp nm _ -> nameOcc nm `elem` ["GHC.Prim.~#", "GHC.Internal.Prim.~#"]
    _ -> False

  hasRep = \case
    RepLeaf {} -> True
    NonRepLeaf {} -> False
    Product {} -> True

  hasNonRep = \case
    RepLeaf {} -> False
    NonRepLeaf {} -> True
    Product {} -> True

-- | The parts of a 'FieldShape' in order: the field indices that lead to the
-- part, whether it is representable, and its type.
fieldLeaves :: FieldShape -> [([Int], Bool, Type)]
fieldLeaves = go []
 where
  go path = \case
    RepLeaf ty -> [(reverse path, True, ty)]
    NonRepLeaf ty -> [(reverse path, False, ty)]
    Product _ _ _ fields -> concat (zipWith (\j -> go (j : path)) [0 ..] fields)

-- | Build a value of the given shape, taking its parts in order from the
-- given representable and non-representable terms.
rebuildProduct :: [Term] -> [Term] -> FieldShape -> (([Term], [Term]), Term)
rebuildProduct (r : rs) ns (RepLeaf _) = ((rs, ns), r)
rebuildProduct rs (n : ns) (NonRepLeaf _) = ((rs, ns), n)
rebuildProduct rs ns (Product _ dc tyArgs fields) =
  let (rest, args) = List.mapAccumL (\(a, b) -> rebuildProduct a b) (rs, ns) fields
   in (rest, mkApps (Data dc) (map Right tyArgs <> map Left args))
rebuildProduct _ _ _ = error "rebuildProduct: not enough terms"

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
                    if | isRecBndr -> return e
                       -- Type arguments can still mention type variables bound
                       -- in the context, which rules out caching. Note that
                       -- closedness for the term is already checked in
                      -- 'expressionHasWork'.
                       | all isClosed (rights args) -> do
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
          let e'Ty = inferCoreTypeOf tcm e'
          return (isSignalType tcm e'Ty)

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
                      -- caching only worth it from a certain size onwards, otherwise
                      -- the caching mechanism itself brings more of an overhead.
                      if termSizeSmallerThan sizeLimit topB then
                        changed (mkTicks topB ticks)
                      else do
                        b <- normalizeTopLvlBndr False f top
                        changed (mkTicks (bindingTerm b) ticks)
                _ -> return e

inlineWorkFreeWorker _ e = return e
{-# SCC inlineWorkFreeWorker #-}
