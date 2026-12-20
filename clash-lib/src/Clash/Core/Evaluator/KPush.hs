{-|
  Copyright   :  (C) 2006, The University of Glasgow
                     2020,2026, QBayLogic B.V.
  License     :  BSD2 (see the file LICENSE)
  Maintainer  :  QBayLogic B.V. <devops@qbaylogic.com>

  KPush as described in:

  Stephanie Weirich, Justin Hsu, Richard A. Eisenberg,
  "System FC with Explicit Kind Equality",
  ICFP '13, Boston, Massachusetts, USA.

  and mostly derived from GHC's @pushCoDataCon@:

  https://github.com/ghc/ghc/blob/0c5ed5c7eb30bc5462b67ff097c3388597265a4b/compiler/GHC/Core/SimpleOpt.hs#L1472-L1532

  KPush moves a cast on a data-constructor application into the arguments of
  that data constructor:

  > (K exTys args) ▷ (T tys ~ T tys')  ⇒  K exTys' args'

  so that a case-decomposition can match on the constructor directly.
-}

{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ViewPatterns #-}

module Clash.Core.Evaluator.KPush
  ( kpush
  )
where

import qualified Control.Lens as Lens
import qualified Control.Monad as Monad
import qualified Data.Maybe as Maybe
import qualified Data.List.Extra as List

import Clash.Core.DataCon (DataCon (..))
import Clash.Core.FreeVars (typeFreeVars)
import Clash.Core.Name (nameOcc)
import Clash.Core.Term (PrimInfo (..), Term (..))
import Clash.Core.TyCon (TyCon (tyConArity), TyConMap)
import Clash.Core.Type
  (Type (..), TypeView (..), mkFunTy, mkTyConApp, splitFunForallTy, tyView)
import Clash.Core.Util (castEqType)
import Clash.Core.Var (Var (..), TyVar)
import Clash.Core.VarEnv
  (InScopeSet, VarEnv, eltsVarSet, extendInScopeSet, extendInScopeSetList,
   extendVarEnv, mkInScopeSet, mkVarEnv, lookupVarEnv, uniqAway, unitVarSet)
import qualified Clash.Data.UniqMap as UniqMap

-- | A coercion between two types. Clash's core language does not have
-- evidence-carrying coercions; a cast is fully described by its source and
-- target type.
type Coercion = (Type, Type)

-- | Push a coercion on a data-constructor application into the arguments of
-- the data constructor. Returns 'Nothing' when the coercion cannot be
-- decomposed, e.g. when its target is a (stuck) type-family application:
--
-- > (K x y) ▷ (T a ~ S [a])
--
-- There is nothing wrong with such a term, but @kpush@ cannot simplify it.
kpush :: TyConMap -> DataCon -> [Either Term Type] -> Coercion -> Maybe [Either Term Type]
kpush tcm dc args (fromTy,toTy)
  | castEqType tcm fromTy toTy -- Refl
  = Just args

  | TyConApp toTc toTcArgTys <- tyView toTy
  , TyConApp fromTc _ <- tyView fromTy
  , fromTc == toTc
  , TyConApp dTc _ <- tyView (snd (splitFunForallTy (dcType dc)))
  , dTc == toTc
  = do
    let nonUnivArgs      = List.dropList (dcUnivTyVars dc) args
        (exArgs,valArgs) = List.splitAtList (dcExtTyVars dc) nonUnivArgs
    exTys <- traverse (either (const Nothing) Just) exArgs
    valTms <- traverse (either Just (const Nothing)) valArgs

    tc <- UniqMap.lookup toTc tcm
    omegas <- decomposeCo (tyConArity tc) (fromTy,toTy)

    let freeVars = Lens.foldMapOf typeFreeVars unitVarSet
        inScope = List.foldl' (\is -> extendInScopeSetList is . eltsVarSet . freeVars)
                    (mkInScopeSet (foldMap (\(l,r) -> freeVars l <> freeVars r) omegas))
                    exTys
        -- The universal type variables are lifted to the decomposed
        -- coercions, the existential ones to themselves.
        univEnv = mkVarEnv (zip (dcUnivTyVars dc) omegas)
        exCo env (v, exTy) = do
          co <- liftCo env inScope (varType v)
          (,) v <$> mkGReflRightCo exTy co

    Monad.guard (length (dcUnivTyVars dc) == length omegas)
    Monad.guard (length (dcExtTyVars dc) == length exTys)
    Monad.guard (length (dcArgTys dc) == length valTms)
    -- The existential type variables are lifted in an environment that has
    -- the universal ones, as their kinds can mention those.
    exCos <- traverse (exCo univEnv) (zip (dcExtTyVars dc) exTys)
    let coEnv = mkVarEnv (zip (dcUnivTyVars dc) omegas ++ exCos)
        toExArgs = map (snd . snd) exCos

        castArg argTy arg = liftCo coEnv inScope argTy >>= mkCast arg

        mkCast arg (ty1,ty2)
          | castEqType tcm ty1 ty2
          = Just arg

        mkCast (Cast arg ty1 _) (_,ty2)
          = Just (Cast arg ty1 ty2)

        mkCast (Tick t arg) co
          = Tick t <$> mkCast arg co

        mkCast (TyApp p@(Prim (PrimInfo {primName = "_CO_"})) _) (lCo,rCo)
          -- (co :: s1 ~# t1) |> (s1 ~# t1) ~ (s2 ~# t2)  ::  (s2 ~# t2)
          | TyConApp lCoTcNm@(nameOcc -> "GHC.Prim.~#") _ <- tyView lCo
          = do
            tcCo <- UniqMap.lookup lCoTcNm tcm
            coList <- decomposeCo (tyConArity tcCo) (lCo,rCo)
            case coList of
              (_g2:_g1:_) -> Just (TyApp p rCo)
              _ -> Nothing

        mkCast arg (ty1,ty2)
          = Just (Cast arg ty1 ty2)

    newValArgs <- sequence (zipWith castArg (dcArgTys dc) valTms)
    Just (map Right toTcArgTys ++ map Right toExArgs ++ map Left newValArgs)
  | otherwise
  = Nothing

-- | This breaks a 'Coercion' with type @T A B C ~ T D E F@ into
-- a list of 'Coercion's of kinds @A ~ D@, @B ~ E@ and @E ~ F@. Hence:
--
-- > decomposeCo 3 c [r1, r2, r3] = [nth r1 0 c, nth r2 1 c, nth r3 2 c]
decomposeCo ::
  -- | Arity
  Int ->
  -- | Coercion
  Coercion ->
  -- | Decomposed coercions
  Maybe [Coercion]
decomposeCo n (tyView -> TyConApp _ args1,tyView -> TyConApp _ args2) =
  go n args1 args2
  where
  go 0 _ _ = Just []
  go m (t1:rest1) (t2:rest2) = ((t1,t2):) <$> go (m-1) rest1 rest2
  go _ _ _ = Nothing
decomposeCo _ _ = Nothing

-- | Lift a type to a coercion: replace the type variables by the left-hand
-- and right-hand types of the coercions they map to. 'Nothing' for kind
-- coercions, which Clash does not support.
liftCo :: VarEnv Coercion -> InScopeSet -> Type -> Maybe Coercion
liftCo env inScope tyC = case tyView tyC of
  OtherType oTy -> case oTy of
    AnnType _ tyA -> go tyA
    VarTy tv -> Just (Maybe.fromMaybe (VarTy tv, VarTy tv) (lookupVarEnv tv env))
    LitTy {} -> Just (oTy,oTy) -- Refl
    AppTy lTy rTy -> do
      (lTyL,lTyR) <- go lTy
      (rTyL,rTyR) <- go rTy
      Just (AppTy lTyL rTyL,AppTy lTyR rTyR)
    ForAllTy tv tyBody -> do
      kindCo <- go (varType tv)
      let tvN = uniqAway inScope (tv {varType = fst kindCo})
      tvCo <- mkGReflRightCo (VarTy tvN) kindCo
      let envN = extendVarEnv tv tvCo env
      bodyCo <- liftCo envN (extendInScopeSet inScope tvN) tyBody
      mkForallCo tvN kindCo bodyCo
    ConstTy {} -> Nothing
  FunTy lTy rTy -> do
    (lTyL,lTyR) <- go lTy
    (rTyL,rTyR) <- go rTy
    Just (mkFunTy lTyL rTyL,mkFunTy lTyR rTyR)
  TyConApp tcNm tyArgs -> do
    (lArgs,rArgs) <- unzip <$> traverse go tyArgs
    Just (mkTyConApp tcNm lArgs, mkTyConApp tcNm rArgs)
 where
  go = liftCo env inScope

-- | Make a Coercion from a tycovar, a kind coercion, and a body coercion.
-- The kind of the tycovar should be the left-hand kind of the kind coercion.
mkForallCo :: TyVar -> Coercion -> Coercion -> Maybe Coercion
mkForallCo tvN (kL,kR) (bodyL,bodyR)
  | kL == kR
  = Just (ForAllTy tvN bodyL, ForAllTy tvN bodyR)
  | otherwise
  = Nothing

-- | Given @ty :: k1@, @co :: k1 ~ k2@,
-- produces @co' :: ty ~r (ty |> co)@
mkGReflRightCo :: Type -> Coercion -> Maybe Coercion
mkGReflRightCo t (l,r)
  | l == r
  = Just (t,t) -- Refl
  | otherwise
  = Nothing
