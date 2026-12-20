{-|
  Copyright  :  (C) 2012-2016, University of Twente,
                    2016-2017, Myrtle Software Ltd,
                    2017-2018, Google Inc.,
                    2021-2026, QBayLogic B.V.
  License    :  BSD2 (see the file LICENSE)
  Maintainer :  QBayLogic B.V. <devops@qbaylogic.com>

  Transformations for specialization
-}

{-# LANGUAGE CPP #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE NondecreasingIndentation #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

module Clash.Normalize.Transformations.Specialize
  ( appProp
  , appPropWorker
  , constantSpec
  , constantSpecWorker
  , specialize
  , nonRepSpec
  , nonRepSpecWorker
  , typeSpec
  , typeSpecWorker
  , zeroWidthSpec
  , zeroWidthSpecWorker
  , zeroWidthTypeElem
  ) where

import Control.Arrow ((***), (&&&))
import Control.DeepSeq (deepseq)
import Control.Exception (throw)
import Control.Lens ((%=))
import qualified Control.Lens as Lens
import qualified Control.Monad as Monad
import Control.Monad.Extra (orM)
import qualified Control.Monad.Writer as Writer (listen)
import Data.Bifunctor (bimap, first)
import Data.Coerce (coerce)
import qualified Data.Either as Either
import Data.Functor.Const (Const(..))
import qualified Data.Map.Strict as Map
import qualified Data.Maybe as Maybe
import qualified Data.Monoid as Monoid (getAny)
import qualified Data.Set.Ordered as OSet
import qualified Data.Set.Ordered.Extra as OSet
import qualified Data.Text as Text
import qualified Data.Text.Extra as Text
import GHC.BasicTypes.Extra (isNoInline)
import GHC.Stack (HasCallStack)
import GHC.Num.Integer (Integer(IS))
import GHC.Num.Natural (Natural(NS))

import GHC.Types.Basic (InlineSpec (..))

import qualified Clash.Sized.Internal.BitVector as BV (BitVector, fromInteger#)
import qualified Clash.Sized.Internal.Index as I (Index, fromInteger#)
import qualified Clash.Sized.Internal.Signed as S (Signed, fromInteger#)
import qualified Clash.Sized.Internal.Unsigned as U (Unsigned, fromInteger#)

import Clash.Core.DataCon (DataCon(dcArgTys))
import Clash.Core.FreeVars (freeLocalVars, termFreeTyVars, typeFreeVars)
import Clash.Core.HasType
import Clash.Core.Literal (Literal(..))
import Clash.Core.Name
  (NameSort(..), Name(..), appendToName, mkUnsafeInternalName, mkUnsafeSystemName)
import Clash.Core.Pretty (showPpr)
import Clash.Core.Subst
import Clash.Core.Term
  ( Term(..), TickInfo, collectArgs, collectArgsTicks, collectTicks, mkApps, mkTmApps, mkTicks, patIds, Bind(..)
  , patVars, mkAbstraction, PrimInfo(..), WorkInfo(..), IsMultiPrim(..), PrimUnfolding(..))
import Clash.Core.TermInfo (isLocalVar, isVar, isPolyFun)
import Clash.Core.TyCon (TyConMap, tyConDataCons)
import Clash.Core.Type
  (LitTy(NumTy), Type(ForAllTy,LitTy,VarTy), applyFunTy, coreView, splitFunTy
  , splitTyConAppM, normalizeType, mkPolyFunTy, mkTyConApp)
import Clash.Core.TysPrim
import Clash.Core.Util (castEqType, listToLets, mkCast)
import Clash.Core.Var (Var(..), Id, TyVar, isLocalId, mkTyVar)
import Clash.Core.VarEnv
  ( InScopeSet, extendInScopeSet, extendInScopeSetList
  , lookupVarEnv, mkInScopeSet, mkVarSet, unionInScope, elemVarSet)
import qualified Clash.Data.UniqMap as UniqMap
import Clash.Debug (traceIf, traceM)
import Clash.Driver.Types (Binding(..), TransformationInfo(..), hasTransformationInfo)
import Clash.Rewrite.Combinators (topdownR)
import Clash.Rewrite.StrategyDSL
  ( Transformation, onApp, onAppNode, onLam, onTyApp, onTyAppNode
  , toTransformation
  )
import Clash.Rewrite.Types
  ( TransformContext(..), bindings, censor, curFun, extra, keepCasts, tcCache
  , workFreeBinders, debugOpts, topEntities, specializationLimit)
import Clash.Rewrite.Util
  ( mkBinderFor, mkDerivedName, mkFunction, mkTmBinderFor, setChanged, changed
  , isUntranslatableType, normalizeTermTypes, normalizeId, whnfRW)
import Clash.Rewrite.WorkFree (isWorkFree)
import Clash.Normalize.Types
  ( NormRewrite, NormalizeSession, specialisationCache, specialisationHistory)
import Clash.Normalize.Util
  ( constantSpecInfo, csrFoundConstant, csrNewBindings, csrNewTerm
  , recordBinderOrigin)
import Clash.Unique (Unique)
import Clash.Util (ClashException(..))

-- | Propagate arguments of application inwards; except for 'Lam' where the
-- argument becomes let-bound. 'appProp' tries to propagate as many arguments
-- as possible, down as many levels as possible; and should be called in a
-- top-down traversal.
--
-- The idea is that this reduces the number of traversals, which hopefully leads
-- to shorter compile times.
--
-- Note [AppProp no shadowing]
--
-- Case 1.
--
-- Imagine:
--
-- @
-- (case x of
--    D a b -> h a) (f x y)
-- @
--
-- rewriting this to:
--
-- @
-- let b = f x y
-- in  case x of
--       D a b -> h a b
-- @
--
-- is very bad because @b@ in @h a b@ is now bound by the pattern instead of the
-- newly introduced let-binding
--
-- instead we must deshadow w.r.t. the new variable and rewrite to:
--
-- @
-- let b = f x y
-- in  case x of
--       D a b1 -> h a b
-- @
--
-- Case 2.
--
-- Imagine
--
-- @
-- (\\x -> e) u
-- @
--
-- where @u@ has a free variable named @x@, rewriting this to:
--
-- @
-- let x = u
-- in  e
-- @
--
-- would be very bad, because the let-binding suddenly captures the free
-- variable in @u@. To prevent this from happening we over-approximate and check
-- whether @x@ is in the current InScopeSet, and deshadow if that's the case,
-- i.e. we then rewrite to:
--
-- @
-- let x1 = u
-- in  e [x:=x1]
-- @
--
-- Case 3.
--
-- The same for:
--
-- @
-- (let x = w in e) u
-- @
--
-- where @u@ again has a free variable @x@, rewriting this to:
--
-- @
-- let x = w in (e u)
-- @
--
-- would be bad because the let-binding now captures the free variable in @u@.
--
-- To prevent this from happening, we unconditionally deshadow the function part
-- of the application w.r.t. the free variables in the argument part of the
-- application. It is okay to over-approximate in this case and deshadow w.r.t
-- the current InScopeSet.
appProp :: Transformation
appProp = toTransformation "applicationPropagation"
  (onAppNode 'appPropWorker <> onTyAppNode 'appPropWorker)

-- | The application-spine handler of 'appProp'. Matches the constructors it
-- is registered for itself, so it can also be used as a plain uninstrumented
-- rewrite in the traversal inside 'inlineInternalSpecialisationArgument'.
appPropWorker :: HasCallStack => NormRewrite
appPropWorker ctx@(TransformContext is _) node = case node of
  App{} -> propagate
  TyApp{} -> propagate
  _ -> return node
 where
  propagate = do
    let (fun,args,ticks) = collectArgsTicks node
    (eN,hasChanged) <- Writer.listen (go is (deShadowTerm is fun) args ticks)
    if Monoid.getAny hasChanged
      then return eN
      else return node

  go :: InScopeSet -> Term -> [Either Term Type] -> [TickInfo] -> NormalizeSession Term
  go is0 (collectArgsTicks -> (fun,args0@(_:_),ticks0)) args1 ticks1 =
    go is0 fun (args0 ++ args1) (ticks0 ++ ticks1)

  go is0 (Lam v e) (Left arg:args) ticks = do
    setChanged
    bndrs <- Lens.use bindings
    keep <- Lens.view keepCasts
    -- A function that only casts its argument, as 'bundle' and 'unbundle' are
    -- translated to, uses its argument once: no need to let-bind it.
    let castsArgument = keep && isCastOf v e
    orM [pure (castsArgument || isVar arg), isWorkFree workFreeBinders bndrs arg] >>= \case
      True ->
        let subst = extendIdSubst (mkSubst is0) v arg in
        (`mkTicks` ticks) <$> go is0 (substTm "appProp.AppLam" subst e) args []
      False ->
        let is1 = extendInScopeSet is0 v in
        Let (NonRec v arg) <$> go is1 (deShadowTerm is1 e) args ticks

  go is0 (Let (NonRec i x) e) args@(_:_) ticks = do
    setChanged
    let is1 = extendInScopeSet is0 i
    -- XXX: binding should already be deshadowed w.r.t. 'is0'
    Let (NonRec i x) <$> go is1 e args ticks

  go is0 (Let (Rec vs) e) args@(_:_) ticks = do
    setChanged
    let vbs  = map fst vs
        is1  = extendInScopeSetList is0 vbs
    -- XXX: 'vs' should already be deshadowed w.r.t. 'is0'
    Let (Rec vs) <$> go is1 e args ticks

  go is0 (TyLam tv e) (Right t:args) ticks = do
    setChanged
    let subst = extendTvSubst (mkSubst is0) tv t
    (`mkTicks` ticks) <$> go is0 (substTm "appProp.TyAppTyLam" subst e) args []

  go is0 (Case scrut ty0 alts) args0@(_:_) ticks = do
    setChanged
    let isA1 = unionInScope
                 is0
                 ((mkInScopeSet . mkVarSet . concatMap (patVars . fst)) alts)
    (ty1,vs,args1) <- goCaseArg isA1 ty0 [] args0
    case vs of
      [] -> (`mkTicks` ticks) . Case scrut ty1 <$> mapM (goAlt is0 args1) alts
      _  -> do
        let vbs   = map fst vs
            is1   = extendInScopeSetList is0 vbs
            alts1 = map (deShadowAlt is1) alts
        -- TODO I should have a mkNonRecLets :: [LetBinding] -> Term -> Term
        -- function which makes a chain of non-recursive let expressions without
        -- needing to first take the SCCs of all the binders.
        listToLets vs . (`mkTicks` ticks) . Case scrut ty1 <$> mapM (goAlt is1 args1) alts1

  go is0 (Tick sp e) args ticks = do
    setChanged
    go is0 e args (sp:ticks)

  -- Casts are only pushed past arguments when all casts are kept
  go is0 fun@(Cast {}) args@(_:_) ticks = do
    keep <- Lens.view keepCasts
    if keep
      then goCast is0 fun args ticks
      else return (mkApps (mkTicks fun ticks) args)

  go _ fun args ticks = return (mkApps (mkTicks fun ticks) args)

  isCastOf v (Cast x _ _) = isCastOf' v x
  isCastOf v (Tick _ x) = isCastOf v x
  isCastOf _ _ = False

  isCastOf' v (Cast x _ _) = isCastOf' v x
  isCastOf' v (Tick _ x) = isCastOf' v x
  isCastOf' v (Var x) = v == x
  isCastOf' _ _ = False

  -- Merge back-to-back casts on the function part of an application; the
  -- push rules below can then push a single cast in one go, and inverse
  -- casts (e.g. from eta-expanding through a newtype of a function type)
  -- disappear.
  goCast is0 (Cast (collectTicks -> (Cast e fromI toI, ticksI)) from to) args@(_:_) ticks = do
    tcm <- Lens.view tcCache
    if castEqType tcm toI from
      then do
        setChanged
        go is0 (mkCast tcm (mkTicks e ticksI) fromI to) args ticks
      else
        return (mkApps (mkTicks (Cast (mkTicks (Cast e fromI toI) ticksI) from to) ticks) args)

  -- Push rule: move a cast between function types past a term argument
  --
  --   (e ▷ (a → b) ~ (a' → b')) x  ⇒  (e (x ▷ a' ~ a)) ▷ b ~ b'
  goCast is0 (Cast e from to) (Left arg:args) ticks = do
    tcm <- Lens.view tcCache
    case (splitFunTy tcm from, splitFunTy tcm to) of
      (Just (argFrom, resFrom), Just (argTo, resTo)) -> do
        setChanged
        go is0
           (mkCast tcm (App e (mkCast tcm arg argTo argFrom)) resFrom resTo)
           args
           ticks
      -- The body of a binder whose result is a newtype of a function type is
      -- eta-expanded through the newtype. Where such a body is inlined, a
      -- lambda ends up under the cast that unwraps the newtype.
      (Nothing, Just _) | (Lam {}, _) <- collectTicks e -> do
        setChanged
        go is0 (mkCast tcm e (inferCoreTypeOf tcm e) to) (Left arg:args) ticks
      _ -> return (mkApps (mkTicks (Cast e from to) ticks) (Left arg:args))

  -- TPush rule: move a cast between forall-types past a type argument
  --
  --   (e ▷ (∀tv.σ) ~ (∀tv'.σ')) @t  ⇒  (e @t) ▷ σ[tv:=t] ~ σ'[tv':=t]
  goCast is0 (Cast e from to) (Right ty:args) ticks = do
    tcm <- Lens.view tcCache
    case (coreView tcm from, coreView tcm to) of
      (ForAllTy fromTv fromBody, ForAllTy toTv toBody)
        | coreTypeOf fromTv == coreTypeOf toTv -> do
        setChanged
        go is0
           (mkCast tcm (TyApp e ty)
                   (substTyWith [fromTv] [ty] fromBody)
                   (substTyWith [toTv] [ty] toBody))
           args
           ticks
      _ -> return (mkApps (mkTicks (Cast e from to) ticks) (Right ty:args))

  goCast _ fun args ticks = return (mkApps (mkTicks fun ticks) args)

  goAlt is0 args0 (p,e) = do
    let (tvs,ids) = patIds p
        is1       = extendInScopeSetList (extendInScopeSetList is0 tvs) ids
    (p,) <$> go is1 e args0 []

  goCaseArg isA ty0 ls0 (Right t:args0) = do
    tcm <- Lens.view tcCache
    let ty1 = piResultTy tcm ty0 t
    (ty2,ls1,args1) <- goCaseArg isA ty1 ls0 args0
    return (ty2,ls1,Right t:args1)

  goCaseArg isA0 ty0 ls0 (Left arg:args0) = do
    tcm <- Lens.view tcCache
    bndrs <- Lens.use bindings
    let argTy = inferCoreTypeOf tcm arg
        ty1   = applyFunTy tcm ty0 argTy
    orM [pure (isVar arg), isWorkFree workFreeBinders bndrs arg] >>= \case
      True -> do
        (ty2,ls1,args1) <- goCaseArg isA0 ty1 ls0 args0
        return (ty2,ls1,Left arg:args1)
      False -> do
        boundArg <- mkTmBinderFor isA0 tcm (mkDerivedName ctx "app_arg") arg
        let isA1 = extendInScopeSet isA0 boundArg
        (ty2,ls1,args1) <- goCaseArg isA1 ty1 ls0 args0
        return (ty2,(boundArg,arg):ls1,Left (Var boundArg):args1)

  goCaseArg _ ty ls [] = return (ty,ls,[])
{-# SCC appPropWorker #-}

-- | Specialize functions on arguments which are constant, except when they
-- are clock, reset generators.
constantSpec :: Transformation
constantSpec = toTransformation "constantSpec" (onApp 'constantSpecWorker)

-- | The 'App' handler of 'constantSpec'.
constantSpecWorker
  :: HasCallStack
  => TransformContext -> Term -> Term -> Term -> NormalizeSession Term
constantSpecWorker ctx@(TransformContext is0 tfCtx) e e1 e2
  | (Var {}, args) <- collectArgs e1
  , (_, []) <- Either.partitionEithers args
  , null $ Lens.toListOf termFreeTyVars e2
  = do specInfo<- constantSpecInfo ctx e2
       if csrFoundConstant specInfo then
         let newBindings = csrNewBindings specInfo in
         if null newBindings then do
           -- Whole of e2 is constant, we reduce it here eagerly before specialization
           -- because we have observed long running compile times when having
           -- recursively defined constants, see:
           -- https://github.com/clash-lang/clash-compiler/issues/3129
            e2Red <- case collectArgs e2 of
                           (Prim p0, _) -> whnfRW False ctx e2 $ \_ctx1 e2Red -> case e2Red of
                             (collectArgs -> (Prim p1, _)) | primName p0 == primName p1 -> return e2
                             _ -> changed e2Red
                           _ -> return e2
            specialize ctx (App e1 e2Red)
         else do
           -- Parts of e2 are constant
           let is1 = extendInScopeSetList is0 (fst <$> csrNewBindings specInfo)
           (body, isSpec) <- Writer.listen $ specialize
             (TransformContext is1 tfCtx)
             (App e1 (csrNewTerm specInfo))

           if Monoid.getAny isSpec
             then changed (listToLets newBindings body)
             else return e
       else
        -- e2 has no constant parts
        return e
constantSpecWorker _ e _ _ = return e
{-# SCC constantSpecWorker #-}

-- | Specialize an application on its argument
specialize :: NormRewrite
specialize ctx e = case e of
  (TyApp e1 ty) -> specialize' ctx e (collectArgsTicks e1) (Right ty)
  (App e1 e2)   -> specialize' ctx e (collectArgsTicks e1) (Left  e2)
  _             -> return e

{-
Note [ticks and specialization]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
As Clash now distinguishes between ticks in expressions when comparing for
alpha equality, this has a knock-on effect when accessing the specialization
cache. Consider these applications which differ only by ticks:

    f[GlobalId] (\x -> ... x[LocalId])
    f[GlobalId] <tick>(\x -> ... x[LocalId])
    f[GlobalId] (\x -> ... <tick>x[LocalId])

If one of these had been specialized, the other two would hit that term in the
specialization cache, saving Clash from having to re-do work which is in effect
the same. To preserve this behavior, we strip all ticks from the keys for the
specialization cache, see 'specCacheKey'.

TODO While this preserves the old behavior, the old behavior is likely not
quite what we want. Using a value from the specialization cache may change the
ticks present, which can affect naming / debugging information in generated HDL.
We may also not want to look at ticks, as then the specialization cache will
miss on virtually every lookup which could add to normalization time.
-}

{-
Note [bignum literals and specialization]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
GHC represents a small 'Natural' or 'Integer' constant as a constructor applied
to a literal, e.g. @NS 8000##@. The evaluator reads such a constant back as a
plain literal, @8000@, so a constant that went through 'reduceConst' looks
different from one that didn't, even though they're the same value. Both forms
reach 'specialize', for example when a 'KnownDomain' dictionary built by GHC is
passed to a function at one call site, while at another call site the same
dictionary is the result of normalizing an application of a work-free function
(see 'Clash.Normalize.Util.normalizeWorkFreeApp'). To prevent creating two
identical specializations, we use the literal form in the keys of the
specialization cache.
-}

-- | Prepare a term for use as a key in the specialization cache: strip all
-- ticks (see Note [ticks and specialization]) and replace small bignum
-- constants by literals (see Note [bignum literals and specialization]).
specCacheKey :: Term -> Term
specCacheKey = go
 where
  go (Lam i x) = Lam i (go x)
  go (TyLam i x) = TyLam i (go x)
  go (App f x) = case (go f, go x) of
    (Prim p, Literal (WordLiteral w))
      | primName p == Text.showt 'NS -> Literal (NaturalLiteral w)
    (Prim p, Literal (IntLiteral i))
      | primName p == Text.showt 'IS -> Literal (IntegerLiteral i)
    (f', x') -> App f' x'
  go (TyApp f a) = TyApp (go f) a
  go (Let bs x) = Let (goBinds bs) (go x)
  go (Case x ty alts) = Case (go x) ty (fmap go <$> alts)
  go (Cast x a b) = Cast (go x) a b
  go (Tick _ x) = go x
  go x = x

  goBinds (NonRec i x) = NonRec i (go x)
  goBinds (Rec ixs) = Rec (fmap go <$> ixs)

-- | Given two 'InlineSpec's, return the \"strongest\" one. I.e., the one that's
-- closest to @NoInline@ (or @Opaque@ for newer GHCs).
preferNoInline :: InlineSpec -> InlineSpec -> InlineSpec
preferNoInline is0 is1
  | enumInlineSpec is0 >= enumInlineSpec is1 = is0
  | otherwise                                = is1
 where
  enumInlineSpec :: InlineSpec -> Int
  enumInlineSpec = \case
    NoUserInlinePrag {} -> -1
    Inline {} -> 0
    Inlinable {} -> 1
    NoInline {} -> 2
    Opaque {} -> 3

-- | Specialize an application on its argument
specialize'
  :: TransformContext
  -- ^ Transformation context
  -> Term
  -- ^ Original term
  -> (Term, [Either Term Type], [TickInfo])
  -- ^ Function part of the term, split into root and applied arguments
  -> Either Term Type
  -- ^ Argument to specialize on
  -> NormalizeSession Term
specialize' (TransformContext is0 _) e (Var f, args, ticks) specArgIn = do
  opts <- Lens.view debugOpts
  tcm <- Lens.view tcCache

  -- Don't specialize TopEntities
  topEnts <- Lens.view topEntities
  if f `elemVarSet` topEnts
  then do
    case specArgIn of
      Left _ -> do
        traceM ("Not specializing TopEntity: " ++ showPpr (varName f))
        return e
      Right tyArg ->
        traceIf (hasTransformationInfo AppliedTerm opts) ("Dropping type application on TopEntity: " ++ showPpr (varName f) ++ "\ntype:\n" ++ showPpr tyArg) $
        -- TopEntities aren't allowed to be semantically polymorphic.
        -- But using type equality constraints they may be syntactically polymorphic.
        -- > topEntity :: forall dom . (dom ~ "System") => Signal dom Bool -> Signal dom Bool
        -- The TyLam's in the body will have been removed by 'Clash.Normalize.Util.substWithTyEq'.
        -- So we drop the TyApp ("specializing" on it) and change the varType to match.
        let newVarTy = piResultTy tcm (coreTypeOf f) tyArg
        in  changed (mkApps (mkTicks (Var f{varType = newVarTy}) ticks) args)
  else do -- NondecreasingIndentation

  keep <- Lens.view keepCasts
  -- When casts are kept, the types in the argument are not normalized: that
  -- would rewrite one of the types of a cast, but not the types of the casts
  -- next to it, after which they no longer line up.
  let specArg
        | keep = specArgIn
        | otherwise = bimap (normalizeTermTypes tcm) (normalizeType tcm) specArgIn
      -- Create binders and variable references for free variables in 'specArg'
      -- (specBndrsIn,specVars) :: ([Either Id TyVar], [Either Term Type])
      (specBndrsIn,specVars) = specArgBndrsAndVars specArg
      argLen  = length args
      specBndrs :: [Either Id TyVar]
      specBndrs
        | keep = specBndrsIn
        | otherwise = map (first (normalizeId tcm)) specBndrsIn

      -- See Note [ticks and specialization] and
      -- Note [bignum literals and specialization]
      specAbs :: Either Term Type
      specAbs = either (Left . specCacheKey . (`mkAbstraction` specBndrs)) (Right . id) specArg
  -- Determine if 'f' has already been specialized on (a type-normalized) 'specArg'
  specM <- Map.lookup (f,argLen,specAbs) <$> Lens.use (extra.specialisationCache)
  case specM of
    -- Use previously specialized function
    Just f' ->
      traceIf (hasTransformationInfo AppliedTerm opts)
        ("Using previous specialization of " ++ showPpr (varName f) ++ " on " ++
          (either showPpr showPpr) specAbs ++ ": " ++ showPpr (varName f')) $
        changed $ mkApps (mkTicks (Var f') ticks) (args ++ specVars)
    -- Create new specialized function
    Nothing -> do
      -- Determine if we can specialize f
      bodyMaybe <- fmap (UniqMap.lookup f) $ Lens.use bindings
      case bodyMaybe of
        Just (Binding _ sp inl _ bodyTm _) -> do
          -- Determine if we see a sequence of specializations on a growing argument
          specHistM <- UniqMap.lookup f <$> Lens.use (extra.specialisationHistory)
          specLim   <- Lens.view specializationLimit
          if maybe False (> specLim) specHistM
            then throw (ClashException
                        sp
                        (unlines [ "Hit specialization limit " ++ show specLim ++ " on function `" ++ showPpr (varName f) ++ "'.\n"
                                 , "The function `" ++ showPpr f ++ "' is most likely recursive, and looks like it is being indefinitely specialized on a growing argument.\n"
                                 , "Body of `" ++ showPpr f ++ "':\n" ++ showPpr bodyTm ++ "\n"
                                 , "Argument (in position: " ++ show argLen ++ ") that triggered termination:\n" ++ (either showPpr showPpr) specArg
                                 , "Run with '-fclash-spec-limit=N' to increase the specialization limit to N."
                                 ])
                        Nothing)
            else do
              let existingNames = collectBndrsMinusApps bodyTm
                  newNames      = [ mkUnsafeInternalName ("pTS" `Text.append` Text.pack (show n)) n
                                  | n <- [(0::Unique)..]
                                  ]
              -- Make new binders for existing arguments
              (boundArgs,argVars) <- fmap (unzip . map (either (Left &&& Left . Var) (Right &&& Right . VarTy))) $
                                     Monad.zipWithM
                                       (mkBinderFor is0 tcm)
                                       (existingNames ++ newNames)
                                       args
              -- Abstracting over the type arguments (replacing them with
              -- fresh type variables) can produce an ill-typed body when a
              -- term argument is consumed by an instantiated type variable,
              -- e.g. @f :: forall a. Int -> a@ instantiated at a function
              -- type and applied beyond its visible arity. Leave such terms
              -- alone: after 'typeSpec' has specialized away the type
              -- arguments, specializing on the term argument succeeds.
              if keep && Maybe.isNothing (applyTypeToArgsM tcm (coreTypeOf f) (argVars ++ [specArg]))
              then do
                traceIf (hasTransformationInfo AppliedTerm opts)
                  ("Not specializing " ++ showPpr (varName f) ++
                   ": a term argument is applied to a type variable") $
                  return e
              else do -- NondecreasingIndentation

              -- Determine name the resulting specialized function, and the
              -- form of the specialized-on argument
              (newName, inl', specArg') <- case specArg of
                Left a@(collectArgsTicks -> (Var g,gArgs,_gTicks)) -> if isPolyFun tcm a
                    then do
                      -- In case we are specializing on an argument that is a
                      -- global function then we use that function's name as part
                      -- of the name of the specialized higher-order function.
                      -- Additionally, we will return the body of the global
                      -- function, instead of a variable reference to the
                      -- global function.
                      --
                      -- This will turn things like @mealy g@ into a new
                      -- binding where both the body of @mealy@ and @g@
                      -- are inlined, meaning the state-transition-function
                      -- and the memory element will be in a single function.
                      --
                      -- The name of the new function depends on NOINLINE / OPAQUE
                      -- annotations.
                      --
                      --    OPAQUE    | Name for @f g@
                      --   -----------|---------------
                      --    f and g   | f_g
                      --    f         | f
                      --    g         | g
                      --    !f and !g | f_g
                      --
                      -- Finally, we must make sure we do not inline the bodies
                      -- of functions with a Synthesize annotation, as that would
                      -- duplicate Clash compiler work. See also issue #3024
                      gTmM <- fmap (UniqMap.lookup g) $ Lens.use bindings
                      let gBody = if g `elemVarSet` topEnts then
                                    Nothing
                                  else
                                    fmap bindingTerm gTmM
                      return
                        ( specializeName (inl, varName f) (bindingSpec <$> gTmM, varName g)
                        , preferNoInline inl (maybe noUserInline bindingSpec gTmM)
                        , maybe specArg (Left . (`mkApps` gArgs)) gBody
                        )
                    else return (varName f, inl, specArg)
                _ -> return (varName f, inl, specArg)
              -- Create specialized functions
              let (specArg1, specBndrs1)
                    | keep = keepParameterName (drop argLen existingNames) specArg' specBndrs
                    | otherwise = (specArg', specBndrs)
                  newBody = mkAbstraction (mkApps bodyTm (argVars ++ [specArg1])) (boundArgs ++ specBndrs1)
              newf <- mkFunction newName sp inl' newBody
              recordBinderOrigin newf f
              -- Remember specialization
              (extra.specialisationHistory) %= UniqMap.insertWith (+) f 1
              (extra.specialisationCache)  %= Map.insert (f,argLen,specAbs) newf
              -- use specialized function
              let newExpr = mkApps (mkTicks (Var newf) ticks) (args ++ specVars)
              newf `deepseq` changed newExpr
        Nothing -> return e
  where
    noUserInline :: InlineSpec
    noUserInline = NoUserInlinePrag

    specializeName :: (InlineSpec, Name Term) -> (Maybe InlineSpec, Name Term) -> Name Term
    specializeName (spec0, n0) (spec1, n1)
      | (ann0 && ann1) || (not ann0 && not ann1)
      = n0{nameOcc=nameOcc n0 <> "_" <> stripMods (nameOcc n1)}
      | ann0 = n0
      | otherwise = n1
     where
      ann0 = isNoInline spec0
      ann1 = fmap isNoInline spec1 == Just True

    stripMods :: Text.Text -> Text.Text
    stripMods = Text.takeWhileEnd (/= '.')

    -- A parameter that is specialized on a cast of a variable is still a
    -- parameter of the new function. Give it the name it has in the old
    -- function, instead of the name of the variable at the call site.
    keepParameterName
      :: [Name a]
      -- ^ Names of the parameters of the old function, starting at the one
      -- that is specialized
      -> Either Term Type
      -> [Either Id TyVar]
      -> (Either Term Type, [Either Id TyVar])
    keepParameterName (parameter:_) (Left arg) bndrs
      | (Cast arg1 ty1 ty2, ticks1) <- collectTicks arg
      , (Var x, ticks2) <- collectTicks arg1
      , isLocalId x
      = let
          x1 = x {varName = (varName x) { nameOcc = nameOcc parameter
                                         , nameSort = nameSort parameter }}
          rename v = if v == x then x1 else v
        in
          ( Left (mkTicks (Cast (mkTicks (Var x1) ticks2) ty1 ty2) ticks1)
          , map (first rename) bndrs )
    keepParameterName _ arg bndrs = (arg, bndrs)

    collectBndrsMinusApps :: Term -> [Name a]
    collectBndrsMinusApps = reverse . go []
      where
        go bs (Lam v e')    = go (coerce (varName v):bs)  e'
        go bs (TyLam tv e') = go (coerce (varName tv):bs) e'
        go bs (App e' _) = case go [] e' of
          []  -> bs
          bs' -> init bs' ++ bs
        go bs (TyApp e' _) = case go [] e' of
          []  -> bs
          bs' -> init bs' ++ bs
        -- Lambdas after a let (or tick) are still arguments of the function.
        -- E.g. @foo x = let .. in \clk rst -> ..@
        go bs (Let _ e')  = go bs e'
        go bs (Tick _ e') = go bs e'
        go bs _ = bs

-- Specializing non Var's is used by nonRepANF
specialize' _ctx _ (appE,args,ticks) (Left specArg) = do
  -- Create binders and variable references for free variables in 'specArg'
  let (specBndrs,specVars) = specArgBndrsAndVars (Left specArg)
  -- Create specialized function
      newBody = mkAbstraction specArg specBndrs
  -- See if there's an existing binder that's alpha-equivalent to the
  -- specialized function
  existing <- UniqMap.filter ((`aeqTerm` newBody) . bindingTerm) <$> Lens.use bindings
  -- Create a new function if an alpha-equivalent binder doesn't exist
  newf <- case UniqMap.elems existing of
    [] -> do (cf,sp) <- Lens.use curFun
             mkFunction (appendToName (varName cf) "_specF") sp NoUserInlinePrag newBody
    (b:_) -> return (bindingId b)
  -- Create specialized argument
  let newArg  = Left $ mkApps (Var newf) specVars
  -- Use specialized argument
  let newExpr = mkApps (mkTicks appE ticks) (args ++ [newArg])
  changed newExpr

specialize' _ e _ _ = return e

-- Note [Collect free-variables in an insertion-ordered set]
--
-- In order for the specialization cache to work, 'specArgBndrsAndVars' should
-- yield (alpha equivalent) results for the same specialization. While collecting
-- free variables in a given term or type it should therefore keep a stable
-- ordering based on the order in which it finds free vars. To see why,
-- consider the following two pseudo-code calls to 'specialize':
--
--     specialize {f ('a', x[123], y[456])}
--     specialize {f ('b', x[456], y[123])}
--
-- Collecting the binders in a VarSet would yield the following (unique ordered)
-- sets:
--
--     {x[123], y[456]}
--     {y[123], x[456]}
--
-- ..and therefore breaking specializing caching. We now track them in insert-
-- ordered sets, yielding:
--
--     {x[123], y[456]}
--     {x[456], y[123]}
--

-- | Create binders and variable references for free variables in 'specArg'
specArgBndrsAndVars
  :: Either Term Type
  -> ([Either Id TyVar], [Either Term Type])
specArgBndrsAndVars specArg =
  -- See Note [Collect free-variables in an insertion-ordered set]
  let unitFV :: Var a -> Const (OSet.OLSet TyVar, OSet.OLSet Id) (Var a)
      unitFV v@(Id {}) = Const (mempty, coerce (OSet.singleton (coerce v)))
      unitFV v@(TyVar {}) = Const (coerce (OSet.singleton (coerce v)), mempty)

      (specFTVs,specFVs) = case specArg of
        Left tm  -> (OSet.toListL *** OSet.toListL) . getConst $
                    Lens.foldMapOf freeLocalVars unitFV tm
        Right ty -> ( UniqMap.elems
                        (Lens.foldMapOf typeFreeVars (\x -> UniqMap.singletonUnique (coerce x)) ty)
                    , [] :: [Id])

      specTyBndrs = map Right specFTVs
      specTmBndrs = map Left  specFVs

      specTyVars  = map (Right . VarTy) specFTVs
      specTmVars  = map (Left . Var) specFVs

  in  (specTyBndrs ++ specTmBndrs,specTyVars ++ specTmVars)

-- | Specialize functions on their non-representable argument
nonRepSpec :: Transformation
nonRepSpec = toTransformation "nonRepSpec" (onApp 'nonRepSpecWorker)

-- | The 'App' handler of 'nonRepSpec'.
nonRepSpecWorker
  :: HasCallStack
  => TransformContext -> Term -> Term -> Term -> NormalizeSession Term
nonRepSpecWorker ctx e e1 e2
  | (Var {}, args) <- collectArgs e1
  , (_, [])     <- Either.partitionEithers args
  , null $ Lens.toListOf termFreeTyVars e2
  = do tcm <- Lens.view tcCache
       let e2Ty = inferCoreTypeOf tcm e2
       let localVar = isLocalVar e2
       nonRepE2 <- isUntranslatableType False e2Ty
       if nonRepE2 && not localVar
         then do
           e2' <- inlineInternalSpecialisationArgument e2
           specialize ctx (App e1 e2')
         else return e
  where
    -- | If the argument on which we're specializing is an internal function,
    -- one created by the compiler, then inline that function before we
    -- specialize.
    --
    -- We need to do this because otherwise the specialization history won't
    -- recognize the new specialization argument as something the function has
    -- already been specialized on
    inlineInternalSpecialisationArgument
      :: Term
      -> NormalizeSession Term
    inlineInternalSpecialisationArgument app
      | (Var f,fArgs,ticks) <- collectArgsTicks app
      = do
        fTmM <- lookupVarEnv f <$> Lens.use bindings
        case fTmM of
          Just b
            | nameSort (varName (bindingId b)) == Internal
            -> censor (const mempty)
                      (topdownR appPropWorker ctx
                        (mkApps (mkTicks (bindingTerm b) ticks) fArgs))
          _ -> return app
      | otherwise = return app

nonRepSpecWorker _ e _ _ = return e
{-# SCC nonRepSpecWorker #-}

-- | Specialize functions on their type
typeSpec :: Transformation
typeSpec = toTransformation "typeSpec" (onTyApp 'typeSpecWorker)

-- | The 'TyApp' handler of 'typeSpec'.
typeSpecWorker
  :: HasCallStack
  => TransformContext -> Term -> Term -> Type -> NormalizeSession Term
typeSpecWorker ctx e e1 ty
  | (Var {},  args) <- collectArgs e1
  , null $ Lens.toListOf typeFreeVars ty
  , (_, []) <- Either.partitionEithers args
  = specialize ctx e

typeSpecWorker _ e _ _ = return e
{-# SCC typeSpecWorker #-}

-- | Specialize functions on arguments which are zero-width. These arguments
-- can have only one possible value, and specializing on this value may create
-- additional opportunities for transformations to fire.
--
-- As we can't remove zero-width arguements (as transformations cannot change
-- the type of a term), we instead substitute all occurances of a lambda-bound
-- variable with a zero-width type with the only value of that type.
--
zeroWidthSpec :: Transformation
zeroWidthSpec = toTransformation "zeroWidthSpec" (onLam 'zeroWidthSpecWorker)

-- | The 'Lam' handler of 'zeroWidthSpec'.
zeroWidthSpecWorker
  :: HasCallStack
  => TransformContext -> Term -> Id -> Term -> NormalizeSession Term
zeroWidthSpecWorker (TransformContext is _) e i x0 = do
  tcm <- Lens.view tcCache
  let bndrTy = normalizeType tcm (coreTypeOf i)

  case zeroWidthTypeElem tcm bndrTy of
    Just tm ->
      let subst = extendIdSubst (mkSubst is) i tm
          x1 = substTm "zeroWidthSpec" subst x0
       in changed (Lam i x1)

    Nothing ->
      return e
{-# SCC zeroWidthSpecWorker #-}

-- Get the only element of a type, if it is zero-width.
--
zeroWidthTypeElem :: TyConMap -> Type -> Maybe Term
zeroWidthTypeElem tcm ty = do
  (tcNm, args) <- splitTyConAppM ty

  if | nameOcc tcNm == Text.showt ''BV.BitVector
     , [LitTy (NumTy 0)] <- args
     -> return (bitVectorZW tcNm args)

     | nameOcc tcNm == Text.showt ''I.Index
     , [LitTy (NumTy 1)] <- args
     -> return (indexZW tcNm args)

     | nameOcc tcNm == Text.showt ''S.Signed
     , [LitTy (NumTy 0)] <- args
     -> return (signedZW tcNm args)

     | nameOcc tcNm == Text.showt ''U.Unsigned
     , [LitTy (NumTy 0)] <- args
     -> return (unsignedZW tcNm args)

     -- Any other zero-width type should only have a single data constructor
     -- where all fields are also zero-width.
     | otherwise
     -> do
       tc <- UniqMap.lookup tcNm tcm

       case tyConDataCons tc of
         [dc] -> do
           zwArgs <- traverse (zeroWidthTypeElem tcm) (dcArgTys dc)
           return (mkTmApps (Data dc) zwArgs)

         _ ->
           Nothing
 where
  nNm = mkUnsafeSystemName "n" 0
  nTv = mkTyVar typeNatKind nNm

  mkBitVector tcNm =
    let prTy = mkPolyFunTy (mkTyConApp tcNm [VarTy nTv])
                 [Left nTv, Right naturalPrimTy, Right naturalPrimTy, Right integerPrimTy]
     in PrimInfo (Text.showt 'BV.fromInteger#) prTy WorkNever SingleResult NoUnfolding

  bitVectorZW tcNm tyArgs =
    let pr = mkBitVector tcNm
     in mkApps (Prim pr) $ fmap Right tyArgs <>
          [ Left (Literal (NaturalLiteral 0))
          , Left (Literal (NaturalLiteral 0))
          , Left (Literal (IntegerLiteral 0))
          ]

  mkSizedNum tcNm n =
    let prTy = mkPolyFunTy (mkTyConApp tcNm [VarTy nTv])
                 [Left nTv, Right naturalPrimTy, Right integerPrimTy]
     in PrimInfo n prTy WorkNever SingleResult NoUnfolding

  indexZW tcNm tyArgs =
    let pr = mkSizedNum tcNm (Text.showt 'I.fromInteger#)
     in mkApps (Prim pr) $ fmap Right tyArgs <>
          [ Left (Literal (NaturalLiteral 1))
          , Left (Literal (IntegerLiteral 0))
          ]

  signedZW tcNm tyArgs =
    let pr = mkSizedNum tcNm (Text.showt 'S.fromInteger#)
     in mkApps (Prim pr) $ fmap Right tyArgs <>
          [ Left (Literal (NaturalLiteral 0))
          , Left (Literal (IntegerLiteral 0))
          ]

  unsignedZW tcNm tyArgs =
    let pr = mkSizedNum tcNm (Text.showt 'U.fromInteger#)
     in mkApps (Prim pr) $ fmap Right tyArgs <>
          [ Left (Literal (NaturalLiteral 0))
          , Left (Literal (IntegerLiteral 0))
          ]
