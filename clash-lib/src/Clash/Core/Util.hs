{-|
  Copyright   :  (C) 2012-2016, University of Twente,
                     2021-2026, QBayLogic B.V.,
                     2022     , Google Inc.
  License     :  BSD2 (see the file LICENSE)
  Maintainer  :  QBayLogic B.V. <devops@qbaylogic.com>

  Smart constructor and destructor functions for CoreHW
-}

{-# LANGUAGE CPP #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE TemplateHaskell #-}

module Clash.Core.Util where

import Control.Exception.Base (patError)
import GHC.Prim.Panic (absentError)
import Control.Monad.Trans.Except              (Except, throwE, runExcept)
import Data.Bifunctor                          (first, second)
import qualified Data.HashSet                  as HashSet
import qualified Data.Graph                    as Graph
import Data.List                               (mapAccumL, mapAccumR, uncons)
import Data.List.Extra                         (zipEqual)
import Data.List.NonEmpty                      (NonEmpty (..), toList)
import Data.Maybe
  (fromMaybe, isJust, mapMaybe, catMaybes)
import qualified Data.Set                      as Set
import qualified Data.Set.Lens                 as Lens
import qualified Data.Text                     as T
import           Data.Text.Extra               (showt)
import           GHC.Real
  (divZeroError, overflowError, ratioZeroDenominatorError, underflowError)
import           GHC.Stack                     (HasCallStack)

import           GHC.Builtin.Names       (ipClassKey)

import Clash.Core.DataCon
import Clash.Core.EqSolver
import Clash.Core.FreeVars               (freeLocalIds)
import Clash.Core.HasFreeVars
import Clash.Core.HasType
import Clash.Core.Name
  (Name (..), OccName, mkUnsafeInternalName, mkUnsafeSystemName)
import Clash.Core.Pretty                 (showPpr)
import Clash.Core.Subst
import Clash.Core.Term
import Clash.Core.TyCon
  (AlgTyConRhs (..), TyCon (..), TyConMap, tyConDataCons)
import Clash.Core.Type
import Clash.Core.TysPrim                (liftedTypeKind, typeNatKind)
import Clash.Core.Var                    (Id, Var(..), mkLocalId, mkTyVar)
import Clash.Core.VarEnv
import qualified Clash.Data.UniqMap as UniqMap
import Clash.Debug                       (traceIf)
import Clash.Unique                      (fromGhcUnique)
import Clash.Util
import Clash.Util.Supply                 (Supply, freshId)

import {-# SOURCE #-} qualified Clash.Normalize.Primitives as Primitives
import Clash.XException (errorX)

-- | Change the names of variables, both at their binding sites and at the
-- occurrences referring to them, to the names of the variables with the same
-- unique in the given environment. Only the 'varName' of a variable changes,
-- its type and unique stay the same.
--
-- A binder with the same unique as a renamed binder it's in the scope of
-- shadows it, so it keeps its name, as do the occurrences referring to it. In:
--
-- > let x = 5 in (\x -> x + 1) x
--
-- where both binders of @x@ have the same unique, only the let-bound @x@ and
-- the @x@ the lambda is applied to are renamed. Occurrences of variables that
-- aren't bound in the term keep their names, so that they keep matching their
-- binding sites outside of it.
renameIds :: VarEnv Id -> Term -> Term
renameIds renames = go emptyVarEnv
 where
  -- 'env' holds the renames of the binders we're in the scope of
  go env tm = case tm of
    Var v -> Var (maybe v (rename v) (lookupVarEnv v env))
    Lam v e ->
      let (env1, v1) = bndr env v
       in Lam v1 (go env1 e)
    TyLam tv e -> TyLam tv (go env e)
    App f a -> App (go env f) (go env a)
    TyApp e ty -> TyApp (go env e) ty
    Let (NonRec v e) b ->
      let (env1, v1) = bndr env v
       in Let (NonRec v1 (go env e)) (go env1 b)
    Let (Rec bs) b ->
      let (env1, vs1) = mapAccumL bndr env (map fst bs)
       in Let (Rec (zip vs1 (map (go env1 . snd) bs))) (go env1 b)
    Case subj ty alts -> Case (go env subj) ty (map (goAlt env) alts)
    Cast e ty1 ty2 -> Cast (go env e) ty1 ty2
    Tick t e -> Tick (goTick env t) (go env e)
    Data{} -> tm
    Literal{} -> tm
    Prim{} -> tm

  bndr env v
    -- A binder shadowing a renamed binder keeps its name. Map it to itself, so
    -- that binders with the same unique in its scope shadow it too.
    | v `elemVarEnv` env = (extendVarEnv v v env, v)
    | Just v1 <- lookupVarEnv v renames = (extendVarEnv v v1 env, rename v v1)
    | otherwise = (env, v)

  rename v v1 = v {varName = varName v1}

  goAlt env (DataPat dc tvs ids, e) =
    let (env1, ids1) = mapAccumL bndr env ids
     in (DataPat dc tvs ids1, go env1 e)
  goAlt env (p, e) = (p, go env e)

  goTick env (Attributes ty e) = Attributes ty (go env e)
  goTick _ t = t

-- | Rebuild a let expression / let expressions by taking the SCCs of a list
-- of bindings and remaking Let (NonRec ...) ... and Let (Rec ...) ...
--
listToLets :: [LetBinding] -> Term -> Term
listToLets xs body = foldr go body (sccLetBindings xs)
 where
  go (Graph.AcyclicSCC (i, x)) acc = Let (NonRec i x) acc
  go (Graph.CyclicSCC binds) acc = Let (Rec binds) acc

-- Note [Cast-equality oracle]
--
-- All code that merges, eliminates, or aligns casts must use one and the same
-- type equality, otherwise a cast simplified under one equality can render
-- the term ill-typed under another. For example, when two back-to-back casts
--
--   (e ▷ A ~ B) ▷ B' ~ C
--
-- are merged to @e ▷ A ~ C@ because @B@ and @B'@ are equal modulo
-- 'normalizeType', a later *syntactic* alignment check between @A ~ C@ and a
-- neighboring cast may fail even though the term is perfectly fine.
--
-- 'castEqType' is that single equality. It equates types up to
-- alpha-equivalence modulo 'normalizeFamilies', i.e. type families are
-- reduced, but the newtypes that 'coreView' doesn't look through are kept:
-- those equalities are carried by casts at the term level.
castEqType :: TyConMap -> Type -> Type -> Bool
castEqType tcm = go
 where
  -- Simultaneous descent that only falls back to a full 'normalizeFamilies'
  -- for subtrees whose head may change under normalization. Heads that are
  -- inert -- not a type family, not a transparent constraint-evidence
  -- newtype -- survive 'normalizeFamilies' with their head intact, so two
  -- unequal inert heads decide the comparison without normalizing (and
  -- reconstructing) either type. This runs on every @Cast@ node visit in
  -- the normalization fixpoint loops, where the common answer is a cheap
  -- \"not equal\".
  go ty1 ty2 = case (tyView ty1, tyView ty2) of
    (TyConApp tc1 args1, TyConApp tc2 args2)
      | inert tc1, inert tc2
      -> tc1 == tc2
      && length args1 == length args2
      && and (zipWith go args1 args2)
    (FunTy a1 r1, FunTy a2 r2) -> go a1 a2 && go r1 r2
    (FunTy {}, TyConApp tc _) | inert tc -> False
    (TyConApp tc _, FunTy {}) | inert tc -> False
    -- Synthesis attributes are not part of the type of a value
    (OtherType (AnnType _ ty1'), _) -> go ty1' ty2
    (_, OtherType (AnnType _ ty2')) -> go ty1 ty2'
    _ -> normalizeFamilies tcm (stripAllAnnTypes ty1)
      == normalizeFamilies tcm (stripAllAnnTypes ty2)

  -- A head 'normalizeFamilies' cannot rewrite: not a type family
  -- ('FunTyCon'), and not a transparent newtype. Keep in sync with
  -- 'normalizeFamilies'.
  inert tc = case UniqMap.lookup tc tcm of
    Just (FunTyCon {}) -> False
    Just (AlgTyCon {algTcRhs = NewTyCon {}, tyConTransparent}) ->
      not tyConTransparent
    Just _ -> True
    Nothing -> False

-- | Remove the casts that are refl under 'castEqType' from a term, such as
-- the casts GHC inserts for type-level arithmetic (@BitVector (1 + n) ~
-- BitVector (n + 1)@) or for constraint evidence. Without this, every copy of
-- such a cast that inlining makes has to be removed again.
dropReflCasts :: TyConMap -> Term -> Term
dropReflCasts tcm = go
 where
  go (Lam i x) = Lam i (go x)
  go (TyLam i x) = TyLam i (go x)
  go (App f x) = App (go f) (go x)
  go (TyApp f a) = TyApp (go f) a
  go (Let bs x) = Let (goBinds bs) (go x)
  go (Case x ty alts) = Case (go x) ty (fmap go <$> alts)
  go (Cast x from to) = mkCast tcm (go x) from to
  go (Tick t x) = Tick t (go x)
  go x = x

  goBinds (NonRec i x) = NonRec i (go x)
  goBinds (Rec ixs) = Rec (fmap go <$> ixs)

-- | Smart constructor for 'Cast'. Drops casts that are refl under
-- 'castEqType' and merges back-to-back casts.
mkCast :: TyConMap -> Term -> Type -> Type -> Term
mkCast tcm = mkCastWith (castEqType tcm)

-- | Like 'mkCast', but with the given type equality
mkCastWith :: (Type -> Type -> Bool) -> Term -> Type -> Type -> Term
mkCastWith eq x from to
  | eq from to
  = x
mkCastWith eq (Tick i x) from to = Tick i (mkCastWith eq x from to)
mkCastWith eq (Cast x from0 to0) from to
  | eq to0 from
  = mkCastWith eq x from0 to
mkCastWith _ x from to = Cast x from to

-- | Squash an 'AppArg' stack such that all casts are floated outward, using
-- the push rules from \"System FC with Explicit Kind Equality\"
-- (Weirich et al., ICFP '13):
--
-- * Two back-to-back casts merge into one (or disappear when they are each
--   other's inverse under 'castEqType', see Note [Cast-equality oracle]).
--
-- * /Push/: a cast between function types moves past a term argument by
--   casting the argument with the (inverted) argument coercion:
--
--   > (f ▷ (a → b) ~ (a' → b')) x  ⇒  (f (x ▷ a' ~ a)) ▷ b ~ b'
--
-- * /TPush/: a cast between forall-types moves past a type argument by
--   instantiating both sides:
--
--   > (f ▷ (∀tv.σ) ~ (∀tv'.σ')) @t  ⇒  (f @t) ▷ σ[tv:=t] ~ σ'[tv':=t]
--
-- * Ticks float outward past casts.
--
-- Yields the term- and type-arguments, at most one remaining outermost cast,
-- and the collected ticks. Returns 'Nothing' when a cast cannot be pushed
-- (e.g. its endpoints do not decompose, or adjacent casts do not line up);
-- callers must then leave the original term untouched.
squashArgs
  :: TyConMap
  -> [AppArg]
  -> Maybe ([Either Term Type], Maybe (Type, Type), [TickInfo])
squashArgs tcm = go [] [] Nothing
 where
  go acc ticks castM [] =
    Just (reverse acc, castM, reverse ticks)

  go acc ticks castM (TickCtx i : rest) =
    go acc (i:ticks) castM rest

  go acc ticks Nothing (TermArg x : rest) =
    go (Left x:acc) ticks Nothing rest

  go acc ticks Nothing (TypeArg t : rest) =
    go (Right t:acc) ticks Nothing rest

  go acc ticks Nothing (CastCtx from to : rest) =
    go acc ticks (mkCastCtx from to) rest

  -- Merge back-to-back casts
  go acc ticks (Just (from0, to0)) (CastCtx from1 to1 : rest)
    | castEqType tcm to0 from1
    = go acc ticks (mkCastCtx from0 to1) rest
    | otherwise
    = Nothing

  -- Push and TPush
  go acc ticks (Just (from0, to0)) (TermArg x : rest) =
    push acc ticks from0 to0 (Left x) rest
  go acc ticks (Just (from0, to0)) (TypeArg t : rest) =
    push acc ticks from0 to0 (Right t) rest

  push acc ticks from to arg rest = do
    (arg1, from1, to1) <- pushCastArg tcm from to arg
    go (arg1:acc) ticks (mkCastCtx from1 to1) rest

  mkCastCtx from to
    | castEqType tcm from to = Nothing
    | otherwise = Just (from, to)

-- | Move a cast past one argument of the term it casts: the /Push/ rule for a
-- term argument, the /TPush/ rule for a type argument (see 'squashArgs').
-- Yields the argument, cast if needed, and the cast that remains on the
-- result. Returns 'Nothing' when the cast does not decompose.
pushCastArg
  :: TyConMap
  -> Type
  -> Type
  -> Either Term Type
  -> Maybe (Either Term Type, Type, Type)
pushCastArg tcm from to (Left x)
  | Just (argFrom, resFrom) <- splitFunTy tcm from
  , Just (argTo, resTo) <- splitFunTy tcm to
  = Just (Left (mkCast tcm x argTo argFrom), resFrom, resTo)
pushCastArg tcm from to (Right t)
  | ForAllTy fromTv fromBody <- coreView tcm from
  , ForAllTy toTv toBody <- coreView tcm to
  , varType fromTv == varType toTv
  -- 'piResultTy' puts the free variables of the type in scope, so binders
  -- in the bodies are not captured
  = Just (Right t, piResultTy tcm (ForAllTy fromTv fromBody) t, piResultTy tcm (ForAllTy toTv toBody) t)
pushCastArg _ _ _ _ = Nothing

-- | 'collectAppArgs' followed by 'squashArgs'. Yields the applied function,
-- its arguments, at most one outermost cast, and the collected ticks.
-- Returns 'Nothing' when a cast could not be pushed outward.
squashCollectApp
  :: TyConMap
  -> Term
  -> Maybe (Term, [Either Term Type], Maybe (Type, Type), [TickInfo])
squashCollectApp tcm e =
  let (fun, args) = collectAppArgs e
  in  (\(args1, castM, ticks) -> (fun, args1, castM, ticks))
        <$> squashArgs tcm args

-- | The type @forall a . a@
undefinedTy ::Type
undefinedTy =
  let aNm = mkUnsafeSystemName "a" 0
      aTv = (TyVar aNm 0 liftedTypeKind)
  in  ForAllTy aTv (VarTy aTv)

-- | The type @forall a. forall b. a -> b@
unsafeCoerceTy :: Type
unsafeCoerceTy =
  let aNm = mkUnsafeSystemName "a" 0
      aTv = TyVar aNm 0 liftedTypeKind
      bNm = mkUnsafeSystemName "b" 1
      bTv = TyVar bNm 1 liftedTypeKind
  in ForAllTy aTv (ForAllTy bTv (mkFunTy (VarTy aTv) (VarTy bTv)))

-- | Create a vector of supplied elements
mkVec :: DataCon -- ^ The Nil constructor
      -> DataCon -- ^ The Cons (:>) constructor
      -> Type    -- ^ Element type
      -> Integer -- ^ Length of the vector
      -> [Term]  -- ^ Elements to put in the vector
      -> Term
mkVec nilCon consCon resTy = go
  where
    go _ [] = mkApps (Data nilCon) [Right (LitTy (NumTy 0))
                                   ,Right resTy
                                   ,Left  (primCo nilCoTy)
                                   ]

    go n (x:xs) = mkApps (Data consCon) [Right (LitTy (NumTy n))
                                        ,Right resTy
                                        ,Right (LitTy (NumTy (n-1)))
                                        ,Left (primCo (consCoTy n))
                                        ,Left x
                                        ,Left (go (n-1) xs)]

    nilCoTy    = case dataConInstArgTys nilCon [(LitTy (NumTy 0)) ,resTy] of
                   Just (x:_) -> x
                   _ -> error "impossible"
    consCoTy n = case dataConInstArgTys consCon
                                        [(LitTy (NumTy n))
                                        ,resTy
                                        ,(LitTy (NumTy (n-1)))] of
                   Just (x:_) -> x
                   _ -> error "impossible"

-- | Append elements to the supplied vector
appendToVec :: DataCon -- ^ The Cons (:>) constructor
            -> Type    -- ^ Element type
            -> Term    -- ^ The vector to append the elements to
            -> Integer -- ^ Length of the vector
            -> [Term]  -- ^ Elements to append
            -> Term
appendToVec consCon resTy vec = go
  where
    go _ []     = vec
    go n (x:xs) = mkApps (Data consCon) [Right (LitTy (NumTy n))
                                        ,Right resTy
                                        ,Right (LitTy (NumTy (n-1)))
                                        ,Left (primCo (consCoTy n))
                                        ,Left x
                                        ,Left (go (n-1) xs)]

    consCoTy n = case dataConInstArgTys consCon
                                        [(LitTy (NumTy n))
                                        ,resTy
                                        ,(LitTy (NumTy (n-1)))] of
                   Just (x:_) -> x
                   _ -> error "impossible"

-- | Create let-bindings with case-statements that select elements out of a
-- vector. Returns both the variables to which element-selections are bound
-- and the let-bindings
extractElems
  :: HasCallStack
  => Supply
  -- ^ Unique supply
  -> InScopeSet
  -- ^ (Superset of) in scope variables
  -> DataCon
  -- ^ The Cons (:>) constructor
  -> Type
  -- ^ The element type
  -> Char
  -- ^ Char to append to the bound variable names
  -> Integer
  -- ^ Length of the vector
  -> Term
  -- ^ The vector
  -> (Supply, NonEmpty (Term,NonEmpty (Id, Term)))
extractElems supply inScope consCon resTy s maxN vec =
  if maxN >= 1 then
    first fst (go maxN (supply,inScope) vec)
  else
    error "extractElems must be called with maxN >= 1"
 where
  go :: Integer -> (Supply,InScopeSet) -> Term
     -> ((Supply,InScopeSet),NonEmpty (Term, NonEmpty (Id, Term)))
  go n uniqs0 e = fromMaybe (error "extractElems: failed to project elements") $ do
    let tys = [(LitTy (NumTy n)),resTy,(LitTy (NumTy (n-1)))]
    idTys <- dataConInstArgTys consCon tys
    let restTy = last idTys

    let (uniqs1,mTV) = mkUniqSystemTyVar uniqs0 ("m",typeNatKind)
    (uniqs2,[elNId,restNId,co,el,rest]) <- pure $
      mapAccumR mkUniqSystemId uniqs1 $ zipEqual
        ["el" `T.append` (s `T.cons` T.pack (show (maxN-n)))
        ,"rest" `T.append` (s `T.cons` T.pack (show (maxN-n)))
        ,"_co_"
        ,"el"
        ,"rest"
        ]
        (resTy:restTy:idTys)

    let elNVar    = Var elNId
        pat       = DataPat consCon [mTV] [co,el,rest]
        lhs       = Case e resTy  [(pat,Var el)]
        rhs       = Case e restTy [(pat,Var rest)]

    let (uniqs3,restVs) = if n < 2 then (uniqs2,[]) else second toList (go (n-1) uniqs2 (Var restNId))

    return (uniqs3,(elNVar,(elNId, lhs) :| [(restNId, rhs)]) :| restVs)

-- | Create let-bindings with case-statements that select elements out of a
-- tree. Returns both the variables to which element-selections are bound
-- and the let-bindings
extractTElems
  :: Supply
  -- ^ Unique supply
  -> InScopeSet
  -- ^ (Superset of) in scope variables
  -> DataCon
  -- ^ The 'LR' constructor
  -> DataCon
  -- ^ The 'BR' constructor
  -> Type
  -- ^ The element type
  -> Char
  -- ^ Char to append to the bound variable names
  -> Integer
  -- ^ Depth of the tree
  -> Term
  -- ^ The tree
  -> (Supply,([Term],[(Id, Term)]))
extractTElems supply inScope lrCon brCon resTy s maxN tree =
  first fst (go maxN [0..(2^(maxN+1))-2] [0..(2^maxN - 1)] (supply,inScope) tree)
 where
  go :: Integer
     -> [Int]
     -> [Int]
     -> (Supply,InScopeSet)
     -> Term
     -> ((Supply,InScopeSet),([Term],[(Id, Term)]))
  go 0 _ ks uniqs0 e = fromMaybe (error "extractTElems: failed to project elements") $ do
    let tys = [LitTy (NumTy 0),resTy]
    idTys <- dataConInstArgTys lrCon tys
    (k,_) <- uncons ks

    (uniqs1,[elNId,co,el]) <- pure $
      mapAccumR mkUniqSystemId uniqs0 $ zipEqual
        [ "el" `T.append` (s `T.cons` T.pack (show k))
        , "_co_"
        , "el"
        ]
        (resTy:idTys)
    let elNVar = Var elNId
        pat    = DataPat lrCon [] [co,el]
        rhs    = Case e resTy [(pat,Var el)]
    return (uniqs1,([elNVar],[(elNId, rhs)]))

  go n bs ks uniqs0 e = fromMaybe (error "extractTElems: failed to project elements") $ do
    let tys = [LitTy (NumTy n),resTy,LitTy (NumTy (n-1))]
    idTys <- dataConInstArgTys brCon tys

    let (uniqs1,mTV) = mkUniqSystemTyVar uniqs0 ("m",typeNatKind)
    (b0:bL,b1:bR) <- pure (splitAt (length bs `div` 2) bs)
    let brTy = last idTys
    (uniqs2,[ltNId,rtNId,co,lt,rt]) <- pure $
      mapAccumR mkUniqSystemId uniqs1 $ zipEqual
        ["lt" `T.append` (s `T.cons` T.pack (show b0))
        ,"rt" `T.append` (s `T.cons` T.pack (show b1))
        ,"_co_"
        ,"lt"
        ,"rt"
        ]
        (brTy:brTy:idTys)
    let ltVar = Var ltNId
        rtVar = Var rtNId
        pat   = DataPat brCon [mTV] [co,lt,rt]
        ltRhs = Case e brTy [(pat,Var lt)]
        rtRhs = Case e brTy [(pat,Var rt)]

        (kL,kR) = splitAt (length ks `div` 2) ks
        (uniqs3,(lVars,lBinds)) = go (n-1) bL kL uniqs2 ltVar
        (uniqs4,(rVars,rBinds)) = go (n-1) bR kR uniqs3 rtVar

    return ( uniqs4
           , ( lVars ++ rVars
             , (ltNId, ltRhs):(rtNId, rtRhs): (lBinds ++ rBinds)
             )
           )

-- | Create a vector of supplied elements
mkRTree :: DataCon -- ^ The LR constructor
        -> DataCon -- ^ The BR constructor
        -> Type    -- ^ Element type
        -> Integer -- ^ Depth of the tree
        -> [Term]  -- ^ Elements to put in the tree
        -> Term
mkRTree lrCon brCon resTy = go
  where
    go _ [x] = mkApps (Data lrCon) [Right (LitTy (NumTy 0))
                                    ,Right resTy
                                    ,Left  (primCo lrCoTy)
                                    ,Left  x
                                    ]

    go n xs =
      let (xsL,xsR) = splitAt (length xs `div` 2) xs
      in  mkApps (Data brCon) [Right (LitTy (NumTy n))
                              ,Right resTy
                              ,Right (LitTy (NumTy (n-1)))
                              ,Left (primCo (brCoTy n))
                              ,Left (go (n-1) xsL)
                              ,Left (go (n-1) xsR)]

    lrCoTy   = case dataConInstArgTys lrCon [(LitTy (NumTy 0)) ,resTy] of
                 Just (x:_) -> x
                 _ -> error "impossible"
    brCoTy n = case dataConInstArgTys brCon
                                      [(LitTy (NumTy n))
                                      ,resTy
                                      ,(LitTy (NumTy (n-1)))] of
                 Just (x:_) -> x
                 _ -> error "impossible"

-- | Determine whether a type is isomorphic to "Clash.Signal.Internal.Signal"
--
-- It is i.e.:
--
--   * Signal clk a
--   * (Signal clk a, Signal clk b)
--   * Vec n (Signal clk a)
--   * data Wrap = W (Signal clk' Int)
--   * etc.
--
-- This also includes BiSignals, i.e.:
--
--   * BiSignalIn High System Int
--   * etc.
--
isSignalType :: TyConMap -> Type -> Bool
isSignalType tcm ty = go HashSet.empty ty
  where
    go tcSeen (tyView -> TyConApp tcNm args) = case nameOcc tcNm of
      "Clash.Signal.Internal.Signal"      -> True
      "Clash.Signal.BiSignal.BiSignalIn"  -> True
      "Clash.Signal.BiSignal.BiSignalOut" -> True
      _ | tcNm `HashSet.member` tcSeen    -> False -- Do not follow rec types
        | otherwise -> case UniqMap.lookup tcNm tcm of
            Just tc -> let dcs         = tyConDataCons tc
                           dcInsArgTys = concat
                                       $ mapMaybe (`dataConInstArgTys` args) dcs
                           tcSeen'     = HashSet.insert tcNm tcSeen
                       in  any (go tcSeen') dcInsArgTys
            Nothing -> traceIf True ($(curLoc) ++ "isSignalType: " ++ show tcNm
                                     ++ " not found.") False

    go _ _ = False

-- | Determines whether given type is an (alias of en) Enable line.
isEnable
  :: TyConMap
  -> Type
  -> Bool
isEnable m ty0
  | TyConApp (nameOcc -> "Clash.Signal.Internal.Enable") _ <- tyView ty0 = True
  | Just ty1 <- repView1 m ty0 = isEnable m ty1
isEnable _ _ = False

-- | Determines whether given type is an (alias of en) Clock or Reset line
isClockOrReset
  :: TyConMap
  -> Type
  -> Bool
isClockOrReset m (repView1 m -> Just ty)    = isClockOrReset m ty
isClockOrReset _ (tyView -> TyConApp tcNm _) = case nameOcc tcNm of
  "Clash.Signal.Internal.Clock" -> True
  "Clash.Signal.Internal.ClockN" -> True
  "Clash.Signal.Internal.Reset" -> True
  _ -> False
isClockOrReset _ _ = False

tyNatSize :: TyConMap
          -> Type
          -> Except String Integer
tyNatSize m (coreView1 m -> Just ty) = tyNatSize m ty
tyNatSize _ (LitTy (NumTy i))        = return i
tyNatSize _ ty = throwE $ $(curLoc) ++ "Cannot reduce to an integer:\n" ++ showPpr ty


mkUniqSystemTyVar
  :: (Supply, InScopeSet)
  -> (OccName, Kind)
  -> ((Supply, InScopeSet), TyVar)
mkUniqSystemTyVar (supply,inScope) (nm, ki) =
  ((supply',extendInScopeSet inScope v'), v')
 where
  (u,supply') = freshId supply
  v           = mkTyVar ki (mkUnsafeSystemName nm u)
  v'          = uniqAway inScope v

mkUniqSystemId
  :: (Supply, InScopeSet)
  -> (OccName, Type)
  -> ((Supply,InScopeSet), Id)
mkUniqSystemId (supply,inScope) (nm, ty) =
  ((supply',extendInScopeSet inScope v'), v')
 where
  (u,supply') = freshId supply
  v           = mkLocalId ty (mkUnsafeSystemName nm u)
  v'          = uniqAway inScope v

mkUniqInternalId
  :: (Supply, InScopeSet)
  -> (OccName, Type)
  -> ((Supply,InScopeSet), Id)
mkUniqInternalId (supply,inScope) (nm, ty) =
  ((supply',extendInScopeSet inScope v'), v')
 where
  (u,supply') = freshId supply
  v           = mkLocalId ty (mkUnsafeInternalName nm u)
  v'          = uniqAway inScope v


-- | Same as @dataConInstArgTys@, but it tries to compute existentials too,
-- hence the extra argument @TyConMap@. WARNING: It will return the types
-- of non-existentials only
dataConInstArgTysE
  :: HasCallStack
  => InScopeSet
  -> TyConMap
  -> DataCon
  -> [Type]
  -> Maybe [Type]
dataConInstArgTysE is0 tcm (MkData { dcArgTys, dcExtTyVars, dcUnivTyVars }) inst_tys = do
  -- TODO: Check if all existentials were solved (they should be, or the wouldn't have
  -- TODO: been solved in the caseElemExistentials transformation)
  let is1   = extendInScopeSetList is0 dcExtTyVars
      is2   = unionInScope is1 (mkInScopeSet (freeVarsOf inst_tys))
      subst = extendTvSubstList (mkSubst is2) (zipEqual dcUnivTyVars inst_tys)
  go
    (substGlobalsInExistentials is0 dcExtTyVars (zipEqual dcUnivTyVars inst_tys))
    (map (substTy subst) dcArgTys)

 where
  exts = mkVarSet dcExtTyVars
  go
    :: [TyVar]
    -- ^ Existentials
    -> [Type]
    -- ^ Type arguments
    -> Maybe [Type]
    -- ^ Maybe ([type of non-existential])
  go exts0 args0 =
    let eqs = catMaybes (map (typeEq tcm) args0) in
    case solveNonAbsurds tcm exts eqs of
      [] ->
        Just args0
      sols ->
        go exts1 args1
        where
          exts1 = substInExistentialsList is0 exts0 sols
          is2   = extendInScopeSetList is0 exts1
          subst = extendTvSubstList (mkSubst is2) sols
          args1 = map (substTy subst) args0


-- | Given a DataCon and a list of types, the type variables of the DataCon
-- type are substituted for the list of types. The argument types are returned.
--
-- The list of types should be equal to the number of type variables, otherwise
-- @Nothing@ is returned.
dataConInstArgTys :: DataCon -> [Type] -> Maybe [Type]
dataConInstArgTys (MkData { dcArgTys, dcUnivTyVars, dcExtTyVars }) inst_tys =
  -- TODO: Check if inst_tys do not contain any free variables on call sites. If
  -- TODO: they do, this function is unsafe to use.
  let tyvars = dcUnivTyVars ++ dcExtTyVars in
  if length tyvars == length inst_tys then
    Just (map (substTyWith tyvars inst_tys) dcArgTys)
  else
    Nothing

-- | Make a coercion
primCo
  :: Type
  -> Term
primCo ty = Prim (PrimInfo "_CO_" ty WorkNever SingleResult NoUnfolding)

-- | Make an unsafe coercion
primUCo :: Term
primUCo =
  Prim PrimInfo { primName        = "GHC.Prim.unsafeCoerce#"
                , primType        = unsafeCoerceTy
                , primWorkInfo    = WorkNever
                , primMultiResult = SingleResult
                , primUnfolding = NoUnfolding
                }

undefinedPrims :: [T.Text]
undefinedPrims = fmap showt
  [ 'Primitives.undefined
  , 'patError
  , 'error
  , 'errorWithoutStackTrace
  , 'undefined
  , 'absentError
  , 'divZeroError
  , 'overflowError
  , 'ratioZeroDenominatorError
  , 'underflowError
  ]

undefinedXPrims :: [T.Text]
undefinedXPrims = fmap showt
  [ 'Primitives.undefinedX
  , 'errorX
  ]

substArgTys
  :: DataCon
  -> [Type]
  -> [Type]
substArgTys dc args =
  let univTVs = dcUnivTyVars dc
      extTVs  = dcExtTyVars dc
      argsFVs = freeVarsOf args
      is      = mkInScopeSet (argsFVs `unionVarSet` mkVarSet extTVs)
      -- See Note [The substitution invariant]
      subst   = extendTvSubstList (mkSubst is) (univTVs `zipEqual` args)
  in  map (substTy subst) (dcArgTys dc)

-- | Try to reduce an arbitrary type to a literal type (Symbol or Nat),
-- and subsequently extract its String representation
tyLitShow
  :: TyConMap
  -> Type
  -> Except String String
tyLitShow m (coreView1 m -> Just ty) = tyLitShow m ty
tyLitShow _ (LitTy (SymTy s))        = return s
tyLitShow _ (LitTy (NumTy s))        = return (show s)
tyLitShow _ ty = throwE $ $(curLoc) ++ "Cannot reduce to a string:\n" ++ showPpr ty

-- | Helper existential for 'shouldSplit', contains a function that:
--
-- 1. given a term of a type that should be split,
-- 2. creates projections of that term for all the constructor arguments
data Projections where
  Projections :: (forall m . MonadUnique m => InScopeSet -> Term -> m [Term])
              -> Projections

-- | Determine whether we should split away types from a product type, i.e.
-- clocks should always be separate arguments, and not part of a product.
shouldSplit
  :: TyConMap
  -> Type
  -- ^ Type to examine
  -> Maybe ([Term] -> Term, Projections, [Type])
  -- ^ If we want to split values of the given type then we have /Just/:
  --
  -- 1. The (type-applied) data-constructor which, when applied to values of
  --    the types in 3., creates a value of the examined type
  --
  -- 2. Function that give a term of the type we need to split, creates projections
  --    of that term for all the types in 3.
  --
  -- 3. The arguments types of the product we are trying to split.
  --
  -- Note that we only split one level at a time (although we check all the way
  -- down), e.g. given /(Int, (Clock, Bool))/ we return:
  --
  -- > Just ( (,) @Int @(Clock, Bool)
  -- >      , \s -> [case s of (a,b) -> a, case s of (a,b) -> b]
  -- >      , [Int, (Clock, Bool)])
  --
  -- An outer loop is required to subsequently split the /(Clock, Bool)/ tuple.
shouldSplit tcm (tyView ->  TyConApp (nameOcc -> "Clash.Explicit.SimIO.SimIO") [tyArg]) =
  -- We also look through `SimIO` to find things like Files
  shouldSplit tcm tyArg
shouldSplit tcm ty = castSplit <$> shouldSplit0 [] tcm (tyView tyR)
 where
  tyR = repView tcm ty

  -- The product can be wrapped in newtypes: cast to and from the product
  castSplit split@(dc, Projections projections, tys)
    | castEqType tcm ty tyR = split
    | otherwise =
        ( \args -> Cast (dc args) tyR ty
        , Projections (\is0 subj -> projections is0 (mkCast tcm subj ty tyR))
        , tys )

-- | Worker of 'shouldSplit', works on 'TypeView' instead of 'Type'
--
-- The first argument tracks the types on the path from the root, so we don't
-- loop on recursive definitions.
shouldSplit0
  :: [Type]
  -> TyConMap
  -> TypeView
  -> Maybe ([Term] -> Term, Projections, [Type])
shouldSplit0 seen tcm (TyConApp tcNm tyArgs)
  -- Signals may never be (de)constructed with their constructor; when the
  -- element type must be split the argument should be unbundled instead.
  | nameOcc tcNm == "Clash.Signal.Internal.Signal"
  = Nothing
  | notSeen
  , Just tc <- UniqMap.lookup tcNm tcm
  , [dc] <- tyConDataCons tc
  , let dcArgs = substArgTys dc tyArgs
  , let dcArgsLen = length dcArgs
  , dcArgsLen > 1
  , let dcArgVs = map (tyView . repView tcm) dcArgs
  = if any shouldSplitTy dcArgVs && not (isHidden tcNm tyArgs) then
      Just ( mkApps (Data dc) . (map Right tyArgs ++) . map Left
           , Projections
             (\is0 subj -> mapM (mkSelectorCase ($(curLoc) ++ "splitArg") is0 tcm subj 1)
                                [0..dcArgsLen - 1])
           , dcArgs
           )
    else
      Nothing
  | "Clash.Sized.Vector.Vec" <- nameOcc tcNm
  , notSeen
  , [nTy,argTy] <- tyArgs
  , Right n <- runExcept (tyNatSize tcm nTy)
  , n > 1
  , Just tc <- UniqMap.lookup tcNm tcm
  , [nil,cons] <- tyConDataCons tc
  = if shouldSplitTy (tyView (repView tcm argTy)) then
      Just ( mkVec nil cons argTy n
           , Projections (\is0 subj -> mapM (mkVecSelector is0 subj) [0..n-1])
           , replicate (fromInteger n) argTy)
    else
      Nothing
 where
  self = mkTyConApp tcNm tyArgs
  notSeen = not (any (aeqType self) seen)
  seen1 = self : seen

  -- Project the n'th value out of a vector
  --
  -- >>> mkVecSelector subj 0
  -- case subj of Cons x xs -> x
  --
  -- >>> mkVecSelector subj 2
  -- case (case (case subj of Cons x xs -> xs) of Cons x xs -> xs) of Cons x xs -> x
  mkVecSelector :: forall m . MonadUnique m => InScopeSet -> Term -> Integer -> m Term
  mkVecSelector is0 subj 0 =
    mkSelectorCase ($(curLoc) ++ "mkVecSelector") is0 tcm subj 2 1

  mkVecSelector is0 subj !n = do
    subj1 <- mkSelectorCase ($(curLoc) ++ "mkVecSelector") is0 tcm subj 2 2
    mkVecSelector is0 subj1 (n-1)

  shouldSplitTy :: TypeView -> Bool
  shouldSplitTy ty = isJust (shouldSplit0 seen1 tcm ty) || splitTy ty

  -- Hidden constructs (HiddenClock, HiddenReset, ..) don't need to be split
  -- because KnownDomain will be filtered anyway during netlist generation due
  -- to it being a zero-width type
  --
  -- TODO: This currently only handles (IP $x, KnownDomain) given that $x is any
  -- TODO: of the constructs handled in 'splitTy'. In practice this means only
  -- TODO: HiddenClock, HiddenReset, and HiddenEnable are handled. If a user were
  -- TODO: to define their own versions with -for example- the elements of the
  -- TODO: tuple swapped, 'isHidden' wouldn't recognize it. We could generalize
  -- TODO: this in the future.
  --
  isHidden :: Name a -> [Type] -> Bool
  isHidden nm [a1, a2] | TyConApp a2Nm _ <- tyView a2 =
       -- Constraint-tuple type constructors moved from 'GHC.Classes' (<= 9.12)
       -- to 'GHC.Internal.Classes' (>= 9.14); both forms appear here.
       nameOcc nm `elem` [ "GHC.Classes.(%,%)", "GHC.Internal.Classes.(%,%)"
                         , "GHC.Classes.CTuple2", "GHC.Internal.Classes.CTuple2"
                         ]
    && splitTy (tyView (stripIP a1))
    && nameOcc a2Nm == "Clash.Signal.Internal.KnownDomain"
  isHidden _ _ = False

  splitTy (TyConApp tcNm0 _)
    = nameOcc tcNm0 `elem` [ "Clash.Signal.Internal.Clock"
                           , "Clash.Signal.Internal.ClockN"
                           , "Clash.Signal.Internal.Reset"
                           , "Clash.Signal.Internal.Enable"
                           -- iverilog doesn't like it when we put file handles
                           -- in a bitvector, so we need to make sure Clash
                           -- splits them off
                           , "Clash.Explicit.SimIO.File"
                           -- Handle moved to 'GHC.Internal.IO.Handle.Types' on
                           -- GHC >= 9.14.
                           , "GHC.IO.Handle.Types.Handle"
                           , "GHC.Internal.IO.Handle.Types.Handle"
                           ]
  splitTy _ = False

shouldSplit0 _ _ _ = Nothing

-- | Potentially split apart a list of function argument types. e.g. given:
--
-- > [Int,(Clock,(Reset,Bool)),Char]
--
-- we return
--
-- > [Int,Clock,Reset,Bool,Char]
--
-- But we would leave
--
-- > [Int, (Bool,Int), Char]
--
-- unchanged.
splitShouldSplit
  :: TyConMap
  -> [Type]
  -> [Type]
splitShouldSplit tcm = foldr go []
 where
  go ty rest = case shouldSplit tcm ty of
    Just (_,_,tys) -> splitShouldSplit tcm tys ++ rest
    Nothing        -> ty : rest

-- | Strip implicit parameter wrappers (IP)
stripIP :: Type -> Type
stripIP t@(tyView -> TyConApp tcNm [_a1, a2]) =
  if nameUniq tcNm == fromGhcUnique ipClassKey then a2 else t
stripIP t = t

-- | Do an inverse topological sorting of the let-bindings in a let-expression
inverseTopSortLetBindings
  :: HasCallStack
  => [(Id, Term)]
  -> [(Id, Term)]
inverseTopSortLetBindings bndrs0 =
  let (graph,nodeMap,_) =
        Graph.graphFromEdges
          (map (\(i,e) -> let fvs = fmap varUniq
                                    (Set.elems (Lens.setOf freeLocalIds e) )
                          in  ((i,e),varUniq i,fvs)) bndrs0)
      nodes  = postOrd graph
      bndrs1 = map ((\(x,_,_) -> x) . nodeMap) nodes
   in bndrs1
 where
  postOrd :: Graph.Graph -> [Graph.Vertex]
  postOrd g = postorderF (Graph.dff g) []

  postorderF :: Graph.Forest a -> [a] -> [a]
  postorderF ts = foldr (.) id (map postorder ts)

  postorder :: Graph.Tree a -> [a] -> [a]
  postorder (Graph.Node a ts) = postorderF ts . (a :)
{-# SCC inverseTopSortLetBindings #-}

-- | Group let-bindings into cyclic groups and acyclic individual bindings
sccLetBindings
  :: HasCallStack
  => [(Id, Term)]
  -> [Graph.SCC (Id, Term)]
sccLetBindings =
  Graph.stronglyConnComp .
  (map (\(i,e) -> let fvs = fmap varUniq
                            (Set.elems (Lens.setOf freeLocalIds e) )
                  in  ((i,e),varUniq i,fvs)))
{-# SCC sccLetBindings #-}

-- | Make a case-decomposition that extracts a field out of a (Sum-of-)Product type
mkSelectorCase
  :: HasCallStack
  => MonadUnique m
  => String -- ^ Name of the caller of this function
  -> InScopeSet
  -> TyConMap -- ^ TyCon cache
  -> Term -- ^ Subject of the case-composition
  -> Int -- ^ n'th DataCon
  -> Int -- ^ n'th field
  -> m Term
mkSelectorCase caller inScope tcm scrut dcI fieldI = go (inferCoreTypeOf tcm scrut)
  where
    go (repView1 tcm -> Just ty') = go ty'
    go scrutTy@(tyView -> TyConApp tc args) =
      case tyConDataCons (UniqMap.find tc tcm) of
        [] -> cantCreate $(curLoc) ("TyCon has no DataCons: " ++ show tc ++ " " ++ showPpr tc) scrutTy
        dcs | dcI > length dcs -> cantCreate $(curLoc) "DC index exceeds max" scrutTy
            | otherwise -> do
          let dc = indexNote ($(curLoc) ++ "No DC with tag: " ++ show (dcI-1)) dcs (dcI-1)
          let fieldTys =
                fromMaybe (cantCreate $(curLoc) "Cannot instantiate dataCon" scrutTy)
                          (dataConInstArgTysE inScope tcm dc args)
          if fieldI >= length fieldTys
            then cantCreate $(curLoc) "Field index exceed max" scrutTy
            else do
              wildBndrs <- mapM (mkWildValBinder inScope) fieldTys
              let ty = indexNote ($(curLoc) ++ "No DC field#: " ++ show fieldI) fieldTys fieldI
              selBndr <- mkInternalVar inScope "sel" ty
              let bndrs  = take fieldI wildBndrs ++ [selBndr] ++ drop (fieldI+1) wildBndrs
                  pat    = DataPat dc (dcExtTyVars dc) bndrs
                  retVal = Case scrut ty [ (pat, Var selBndr) ]
              return retVal
    go scrutTy = cantCreate $(curLoc) ("Type of subject is not a datatype: " ++ showPpr scrutTy) scrutTy

    cantCreate :: String -> String -> Type -> a
    cantCreate loc info scrutTy = error $ loc ++ "Can't create selector " ++ show (caller,dcI,fieldI) ++ " for: (" ++ showPpr scrut ++ " :: " ++ showPpr scrutTy ++ ")\nAdditional info: " ++ info

-- | Make a binder that should not be referenced
mkWildValBinder
  :: (MonadUnique m)
  => InScopeSet
  -> Type
  -> m Id
mkWildValBinder is = mkInternalVar is "wild"

-- | Make a new, unique, identifier
mkInternalVar
  :: (MonadUnique m)
  => InScopeSet
  -> OccName
  -- ^ Name of the identifier
  -> KindOrType
  -> m Id
mkInternalVar inScope name ty = do
  i <- getUniqueM
  let nm = mkUnsafeInternalName name i
  return (uniqAway inScope (mkLocalId ty nm))
