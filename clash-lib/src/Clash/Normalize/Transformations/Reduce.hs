{-|
  Copyright  :  (C) 2012-2016, University of Twente,
                    2016-2017, Myrtle Software Ltd,
                    2017-2018, Google Inc.,
                    2021-2026, QBayLogic B.V.
  License    :  BSD2 (see the file LICENSE)
  Maintainer :  QBayLogic B.V. <devops@qbaylogic.com>

  Transformations for compile-time reduction of expressions / primitives.
-}

{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE TemplateHaskell #-}

module Clash.Normalize.Transformations.Reduce
  ( reduceBinders
  , reduceConst
  , reduceConstWorker
  , reducePrim
  , reducePrimWorker
  ) where

import qualified Control.Lens as Lens
import Control.Monad.Trans.Except (runExcept)
import qualified Control.Monad.Writer as Writer
import qualified Data.Either as Either
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HashMap
import qualified Data.List.Extra as List
import qualified Data.Maybe as Maybe
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Monoid as Monoid
import Data.Text (Text)
import GHC.Stack (HasCallStack)

import Clash.Core.DataCon (DataCon(..))
import Clash.Core.FreeVars (typeFreeVars)
import Clash.Core.HasType
import Clash.Core.Name (nameOcc)
import Clash.Core.Pretty (showPpr)
import Clash.Core.Subst (Subst, extendIdSubst, substTm)
import Clash.Core.Term
  ( CoreContext(..), LetBinding, PrimInfo(..), Term(..), TickInfo(..)
  , WorkInfo(..), bindToList, collectArgs, collectArgsTicks, mkApps, mkTicks
  , mkTmApps)
import Clash.Core.TyCon (TyCon(..), TyConMap, tyConDataCons)
import Clash.Core.Type
  (Type, TypeView(..), mkTyConApp, splitFunForallTy, tyView, coreView, normalizeType)
import Clash.Core.Util (mkVec, shouldSplit, tyNatSize, mkInternalVar)
import Clash.Core.VarEnv (extendInScopeSet, extendInScopeSetList)
import qualified Clash.Data.UniqMap as UniqMap
import Clash.Normalize.PrimitiveReductions
import Clash.Normalize.Transformations.Specialize (zeroWidthTypeElem)
import Clash.Normalize.Types (NormalizeSession)
import Clash.Normalize.Util (shouldReduce)
import Clash.Rewrite.StrategyDSL (Transformation, onApp, toTransformation)
import Clash.Rewrite.Types (TransformContext(..), tcCache, normalizeUltra)
import Clash.Rewrite.Util (changed, isUntranslatableType, setChanged, whnfRW)
import qualified Clash.Sized.Internal.BitVector
import qualified Clash.Sized.RTree
import qualified Clash.Sized.Vector
import Clash.Util (textNameLit)

-- | XXX: is given inverse topologically sorted binders, but returns
-- topologically sorted binders
--
-- TODO: check further speed improvements:
--
-- 1. Store the processed binders in a `Map Expr LetBinding`:
--    * Trades O(1) `cons` and O(n)*aeqTerm `find` for:
--    * O(log n)*aeqTerm `insert` and O(log n)*aeqTerm `lookup`
-- 2. Store the processed binders in a `AEQTrie Expr LetBinding`
--    * Trades O(1) `cons` and O(n)*aeqTerm `find` for:
--    * O(e) `insert` and O(e) `lookup`
reduceBinders
  :: Subst
  -> [LetBinding]
  -> [LetBinding]
  -> NormalizeSession (Subst, [LetBinding])
reduceBinders !subst processed [] = return (subst,processed)
reduceBinders !subst processed ((i,substTm "reduceBinders" subst -> e):rest)
  | (_,_,ticks) <- collectArgsTicks e
  , NoDeDup `notElem` ticks
  , Just (i1,_) <- List.find ((== e) . snd) processed
  = do
    let subst1 = extendIdSubst subst i (Var i1)
    setChanged
    reduceBinders subst1 processed rest
  | otherwise
  = reduceBinders subst ((i,e):processed) rest
{-# SCC reduceBinders #-}

reduceConst :: Transformation
reduceConst = toTransformation "reduceConst" (onApp 'reduceConstWorker)

-- | The 'App' handler of 'reduceConst'.
reduceConstWorker
  :: HasCallStack
  => TransformContext -> Term -> Term -> Term -> NormalizeSession Term
-- An 'App' in an 'AppFun' context is an inner node of an application spine,
-- e.g. the @f a@ inside @f a b c@. Only evaluate at the root (@f a b c@):
-- an under-applied primitive cannot fold, and if @f@ is itself an application
-- (@(g x) a b c@) the evaluator reduces the whole thing to WHNF anyway, so it
-- folds @g x@ as part of folding the root. Skip the evaluator call here.
reduceConstWorker (TransformContext _ (AppFun:_)) e _appFunction _appArgument = return e
reduceConstWorker ctx e _appFunction _appArgument
  | (Prim p0, _) <- collectArgs e
  = whnfRW False ctx e $ \_ctx1 e1 -> case e1 of
      (collectArgs -> (Prim p1, _)) | primName p0 == primName p1 -> return e
      _ -> changed e1

reduceConstWorker _ e _ _ = return e
{-# SCC reduceConstWorker #-}

-- | Replace primitives by their "definition" if they would lead to let-bindings
-- with a non-representable type when a function is in ANF. This happens for
-- example when Clash.Size.Vector.map consumes or produces a vector of
-- non-representable elements.
--
-- This transformation used to be called @reduceNonRepPrim@, but nowadays it
-- also replaces primitives for other reasons: e.g., because they are applied
-- to short vectors, because they occur in a context that should be reduced
-- (see 'shouldReduce'), or because @-fclash-ultra@ is enabled. The conditions
-- differ per primitive, see the handlers in 'reducePrimImpls'.
--
-- Basically what this transformation does is replace a primitive the completely
-- unrolled recursive definition that it represents. e.g.
--
-- > zipWith ($) (xs :: Vec 2 (Int -> Int)) (ys :: Vec 2 Int)
--
-- is replaced by:
--
-- > let (x0  :: (Int -> Int))       = case xs  of (:>) _ x xr -> x
-- >     (xr0 :: Vec 1 (Int -> Int)) = case xs  of (:>) _ x xr -> xr
-- >     (x1  :: (Int -> Int)(       = case xr0 of (:>) _ x xr -> x
-- >     (y0  :: Int)                = case ys  of (:>) _ y yr -> y
-- >     (yr0 :: Vec 1 Int)          = case ys  of (:>) _ y yr -> xr
-- >     (y1  :: Int                 = case yr0 of (:>) _ y yr -> y
-- > in  (($) x0 y0 :> ($) x1 y1 :> Nil)
--
-- Currently, it only handles the functions in 'reducePrimImpls'.
--
-- Note [Unroll shouldSplit types]
-- 1. Certain higher-order functions over Vec, such as map, have specialized
-- code-paths to turn them into generate-for loops in HDL, instead of having to
-- having to unroll/inline their recursive definitions, e.g. Clash.Sized.Vector.map
--
-- 2. Clash, in general, translates Haskell product types to VHDL records. This
-- mostly works out fine, there is however one exception: certain synthesis
-- tools, and some HDL simulation tools (like verilator), do not like it when
-- the clock (and certain other global control signals) is contained in a
-- record type; they want them to be separate inputs to the entity/module.
-- And Clash actually does some transformations to try to ensure that values of
-- type Clock do not end up in a VHDL record type.
--
-- The problem is that the transformations in 2. never took into account the
-- specialized code-paths in 1. Making the code-paths in 1. aware of the
-- transformations in 2. is really not worth the effort for such a niche case.
-- It's easier to just unroll the recursive definitions.
--
-- See https://github.com/clash-lang/clash-compiler/issues/1606
reducePrim :: Transformation
reducePrim =
  toTransformation "reducePrim" (onApp 'reducePrimWorker)

-- | The 'Clash.Core.Term.App' handler of 'reducePrim'.
reducePrimWorker
  :: HasCallStack
  => TransformContext -> Term -> Term -> Term -> NormalizeSession Term
-- Only consider the root of an application spine (see 'reduceConst'): the root
-- sees all arguments, and the @Vec 0@-to-@Nil@ rewrite below is only
-- type-correct at the root, where no more arguments follow.
reducePrimWorker (TransformContext _ (AppFun:_)) e _appFunction _appArgument = return e
reducePrimWorker c e _appFunction _appArgument
  | (Prim p, args, ticks) <- collectArgsTicks e
  = do
    tcm <- Lens.view tcCache
    let handlerM = HashMap.lookup (primName p) reducePrimImpls
    -- Every primitive whose result type is @Vec 0 a@ reduces to @Nil@, not
    -- just the ones with a handler. That takes the type of the applied
    -- primitive, which is expensive to infer, so for a primitive without a
    -- handler it is only inferred when the primitive's declared type shows a
    -- @Vec@ result is possible at all. That rules out the vast majority of
    -- them.
    if Maybe.isNothing handlerM && not (mayReturnVec tcm (primType p))
    then return e
    else do
      let eTy = inferCoreTypeOf tcm e
      let (remainingArgTys, resTy) = splitFunForallTy eTy
      let tv = tyView (coreView tcm resTy)
      case zeroLengthVecTerm tcm tv of
        -- Only replace the whole application by @Nil@ if the primitive is
        -- fully applied (a partially applied primitive has a function type,
        -- so replacing it by @Nil@ would change its arity) and if it does
        -- not always perform work (e.g. blackboxes like an VIO must be
        -- rendered even if their result is zero-width).
        Just nilE
          | null remainingArgTys
          , primWorkInfo p /= WorkAlways
          -> changed (mkTicks nilE ticks)
        _ -> case handlerM of
          Nothing -> return e
          Just handler -> do
            -- See Note [Reduce non-representable vector arguments first]
            reducedArgs <- reduceNonRepVecArgument c p args
            case reducedArgs of
              Just args1 -> return (mkTicks (mkApps (Prim p) args1) ticks)
              Nothing -> do
                ultraArg <- Lens.view normalizeUltra
                handler ReducePrimContext
                  { transformContext = c
                  , originalTerm = e
                  , primInfo = p
                  , primArguments = args
                  , primTicks = ticks
                  , tyConMap = tcm
                  , ultra = ultraArg
                  , termType = eTy
                  , resultType = resTy
                  , resultTypeView = tv
                  }

reducePrimWorker _ e _ _ = return e
{-# SCC reducePrimWorker #-}

{- Note [Reduce non-representable vector arguments first]
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
Unrolling a primitive one step takes the head and the tail of its vector
argument. A non-representable vector cannot be let-bound to share it between
the two (see 'shareVec'). If it is an unreduced primitive application, such as
the inner @zipWith@ of @f <$> xs <*> ys <*> zs@, each copy is then unrolled on
its own before 'caseCon' can select from it: @n@ such levels over vectors of
length @m@ take about @m^n@ unrollings.

We therefore first reduce the primitive applications on the spine of such an
argument, until it is a chain of 'Cons'. 'extractHeadTail' takes a 'Cons' apart
without copying it, and 'caseCon' selects from a copied 'Cons' in one step.
-}

-- | Reduce one primitive application on the spine of a non-representable
-- vector argument of the given primitive. Returns the new arguments if it did.
-- See Note [Reduce non-representable vector arguments first].
reduceNonRepVecArgument
  :: TransformContext
  -> PrimInfo
  -> [Either Term Type]
  -> NormalizeSession (Maybe [Either Term Type])
reduceNonRepVecArgument (TransformContext is0 ctx0) p = go 0 0
 where
  go :: Int -> Int -> [Either Term Type] -> NormalizeSession (Maybe [Either Term Type])
  go _ _ [] = return Nothing
  go nTys nTms (Right ty : rest) = fmap (Right ty :) <$> go (nTys + 1) nTms rest
  go nTys nTms (Left tm : rest) = do
    -- The context the traversal gives this argument
    let ctx1 = AppArg (Just (primName p, nTys, nTms)) : map argContext rest <> ctx0
    reduced <- reduceSpine (TransformContext is0 ctx1) tm
    case reduced of
      Just tm1 -> return (Just (Left tm1 : rest))
      Nothing -> fmap (Left tm :) <$> go nTys (nTms + 1) rest

  argContext (Left _) = AppFun
  argContext (Right _) = TyAppC

  reduceSpine :: TransformContext -> Term -> NormalizeSession (Maybe Term)
  reduceSpine c@(TransformContext is ctx) e = case e of
    Tick t e1 ->
      fmap (Tick t) <$> reduceSpine (TransformContext is (TickC t : ctx)) e1
    Let b body -> do
      let bs = bindToList b
          is1 = extendInScopeSetList is (map fst bs)
      fmap (Let b) <$> reduceSpine (TransformContext is1 (LetBody bs : ctx)) body
    App f a
      -- Continue with the tail of a 'Cons'
      | (Data dc, _) <- collectArgs f
      , nameOcc (dcName dc) == consName
      -> fmap (App f) <$> reduceSpine (TransformContext is (AppArg Nothing : ctx)) a
      | (Prim q, _) <- collectArgs e
      , HashMap.member (primName q) reducePrimImpls
      -> do
        tcm <- Lens.view tcCache
        let ty = inferCoreTypeOf tcm e
        case tyView (coreView tcm ty) of
          TyConApp tcNm _ | nameOcc tcNm == vecTcName -> do
            nonRep <- isUntranslatableType_not_poly ty
            if nonRep then do
              (e1, Monoid.getAny -> hasChanged) <-
                Writer.listen (reducePrimWorker c e f a)
              return (if hasChanged then Just e1 else Nothing)
            else
              return Nothing
          _ -> return Nothing
    _ -> return Nothing

  consName = $(textNameLit 'Clash.Sized.Vector.Cons)

-- | The name of the 'Clash.Sized.Vector.Vec' type constructor.
vecTcName :: Text
vecTcName = $(textNameLit ''Clash.Sized.Vector.Vec)

-- | If the given type view is @Vec 0 a@, return the corresponding @Nil@ term.
zeroLengthVecTerm :: TyConMap -> TypeView -> Maybe Term
zeroLengthVecTerm tcm tv
  | TyConApp vecTcNm [nTy, aTy] <- tv
  , nameOcc vecTcNm == vecTcName
  , Right 0 <- runExcept (tyNatSize tcm nTy)
  = Just $ fromMaybe (error "reducePrim: unable to create Vec DCs") $ do
      vecTc <- UniqMap.lookup vecTcNm tcm
      [nilCon,consCon] <- pure (tyConDataCons vecTc)
      return (mkVec nilCon consCon aTy 0 [])
  | otherwise
  = Nothing

-- | Can applying the primitive produce a value whose type has
-- 'Clash.Sized.Vector.Vec' at its head? This is decided from the primitive's
-- declared type, which is readily available, rather than from the type of the
-- applied primitive, which has to be inferred.
--
-- A result headed by a concrete type constructor other than @Vec@ can never
-- instantiate to a @Vec@. Everything else -- type variables, type families,
-- type constructors we know nothing about -- might, and yields 'True'.
-- Over-approximating is sound: a 'True' only makes 'reducePrim' infer
-- the type of the applied primitive and ask 'zeroLengthVecTerm' for a verdict.
mayReturnVec :: TyConMap -> Type -> Bool
mayReturnVec tcm ty = case tyView (snd (splitFunForallTy ty)) of
  TyConApp tcNm _
    | nameOcc tcNm == vecTcName -> True
    | otherwise -> case UniqMap.lookup tcNm tcm of
        -- Type families might reduce to a 'Vec'
        Just FunTyCon{} -> True
        Just _ -> False
        Nothing -> True
  _ -> True

-- | Everything the handlers in 'reducePrimImpls' receive from the
-- dispatch site in 'reducePrim'.
data ReducePrimContext = ReducePrimContext
  { transformContext :: TransformContext
  , originalTerm :: Term
    -- ^ The primitive applied to its arguments
  , primInfo :: PrimInfo
  , primArguments :: [Either Term Type]
  , primTicks :: [TickInfo]
  , tyConMap :: TyConMap
  , ultra :: Bool
    -- ^ Whether @-fclash-ultra@ is enabled
  , termType :: Type
    -- ^ The type of 'originalTerm'
  , resultType :: Type
    -- ^ 'termType' stripped of its quantifiers and function arguments
  , resultTypeView :: TypeView
    -- ^ 'tyView' of 'resultType'
  }

-- | A handler for a specific primitive in 'reducePrimImpls'.
type ReducePrimHandler
  = ReducePrimContext -> NormalizeSession Term

-- | The primitives 'reducePrim' can reduce, keyed on primitive
-- name. The handlers are the arms of the @case@ expression this map replaced;
-- a handler whose guards do not apply returns 'originalTerm' unchanged, like
-- the fall-through of the @case@ did.
reducePrimImpls :: HashMap Text ReducePrimHandler
reducePrimImpls = HashMap.fromList
  [ ($(textNameLit 'Clash.Sized.Vector.zipWith), reduceZipWithHandler)
  , ($(textNameLit 'Clash.Sized.Vector.map), reduceMapHandler)
  , ($(textNameLit 'Clash.Sized.Vector.traverse#), reduceTraverseHandler)
  , ($(textNameLit 'Clash.Sized.Vector.fold), reduceFoldHandler)
  , ($(textNameLit 'Clash.Sized.Vector.foldr), reduceFoldrHandler)
  , ($(textNameLit 'Clash.Sized.Vector.dfold), reduceDFoldHandler)
  , ($(textNameLit '(Clash.Sized.Vector.++)), reduceAppendHandler)
  , ($(textNameLit 'Clash.Sized.Vector.head), reduceHeadHandler)
  , ($(textNameLit 'Clash.Sized.Vector.tail), reduceTailHandler)
  , ($(textNameLit 'Clash.Sized.Vector.last), reduceLastHandler)
  , ($(textNameLit 'Clash.Sized.Vector.init), reduceInitHandler)
  , ($(textNameLit 'Clash.Sized.Vector.unconcat), reduceUnconcatHandler)
  , ($(textNameLit 'Clash.Sized.Vector.transpose), reduceTransposeHandler)
  , ($(textNameLit 'Clash.Sized.Vector.replicate), reduceReplicateHandler)
  -- replace_int and index_int are not exported from Clash.Sized.Vector, so
  -- their names cannot be quoted
  , ("Clash.Sized.Vector.replace_int", reduceReplaceIntHandler)
  , ("Clash.Sized.Vector.index_int", reduceIndexIntHandler)
  , ($(textNameLit 'Clash.Sized.Vector.imap), reduceImapHandler)
  , ($(textNameLit 'Clash.Sized.Vector.iterateI), reduceIterateIHandler)
  , ($(textNameLit 'Clash.Sized.Vector.dtfold), reduceDTFoldHandler)
  , ($(textNameLit 'Clash.Sized.Vector.reverse), reduceReverseHandler)
  , ($(textNameLit 'Clash.Sized.RTree.tdfold), reduceTDFoldHandler)
  , ($(textNameLit 'Clash.Sized.RTree.treplicate), reduceTReplicateHandler)
  , ($(textNameLit 'Clash.Sized.Internal.BitVector.split#), reduceSplitHandler)
  , ($(textNameLit 'Clash.Sized.Internal.BitVector.eq#), reduceEqHandler)
  ]

reduceZipWithHandler :: ReducePrimHandler
reduceZipWithHandler ReducePrimContext{..}
  | (tmArgs,[lhsElTy,rhsElty,resElTy,nTy]) <- Either.partitionEithers primArguments
  , TyConApp vecTcNm _ <- resultTypeView
  , let lhsTy = mkTyConApp vecTcNm [nTy,lhsElTy]
  , let rhsTy = mkTyConApp vecTcNm [nTy,rhsElty]
  = case runExcept (tyNatSize tyConMap nTy) of
      Right n -> do
        lhsNonRep <- isUntranslatableType_not_poly lhsElTy
        rhsNonRep <- isUntranslatableType_not_poly rhsElty
        resNonRep <- isUntranslatableType_not_poly resElTy
        shouldReduce1 <- List.orM [ pure (ultra || n < 2)
                             , shouldReduce (tfContext transformContext)
                             , pure (lhsNonRep || rhsNonRep || resNonRep)
                             -- Note [Unroll shouldSplit types]
                             , pure (any (Maybe.isJust . shouldSplit tyConMap)
                                         [lhsTy,rhsTy,resultType]) ]
        if shouldReduce1
           then abstractOverMissingArgs primTicks tmArgs termType transformContext
                  (reduceZipWith primInfo n lhsElTy rhsElty resElTy
                     (not lhsNonRep) (not rhsNonRep))
           else return originalTerm
      _ -> return originalTerm
  | length primArguments >= 4
  = error ("reducePrim: zipWith bad args" <> showPpr originalTerm)
  | otherwise
  = return originalTerm

reduceMapHandler :: ReducePrimHandler
reduceMapHandler ReducePrimContext{..}
  | (tmArgs,[argElTy,resElTy,nTy]) <- Either.partitionEithers primArguments
  , TyConApp vecTcNm _ <- resultTypeView
  , let argTy = mkTyConApp vecTcNm [nTy,argElTy]
  = case runExcept (tyNatSize tyConMap nTy) of
      Right n -> do
        argNonRep <- isUntranslatableType_not_poly argElTy
        resNonRep <- isUntranslatableType_not_poly resElTy
        shouldReduce1 <- List.orM [ pure (ultra || n < 2 )
                             , shouldReduce (tfContext transformContext)
                             , pure (argNonRep || resNonRep)
                             -- Note [Unroll shouldSplit types]
                             , pure (any (Maybe.isJust . shouldSplit tyConMap)
                                         [argTy,resultType]) ]
        if shouldReduce1
           then abstractOverMissingArgs primTicks tmArgs termType transformContext
                  (reduceMap primInfo n argElTy resElTy (not argNonRep))
           else return originalTerm
      _ -> return originalTerm
  | length primArguments >= 3
  = error ("reducePrim: map bad args" <> showPpr originalTerm)
  | otherwise
  = return originalTerm

reduceTraverseHandler :: ReducePrimHandler
reduceTraverseHandler ReducePrimContext{..}
  | (tmArgs,[aTy,fTy,bTy,nTy]) <- Either.partitionEithers primArguments
  = case runExcept (tyNatSize tyConMap nTy) of
      Right n -> abstractOverMissingArgs primTicks tmArgs termType transformContext
                   (reduceTraverse n aTy fTy bTy)
      _ -> return originalTerm
  | length primArguments >= 4
  = error ("reducePrim: traverse# bad args" <> showPpr originalTerm)
  | otherwise
  = return originalTerm

reduceFoldHandler :: ReducePrimHandler
reduceFoldHandler ReducePrimContext{..}
  | (tmArgs,[nTy,aTy]) <- Either.partitionEithers primArguments
  , (_:Right argTy:_) <- fst (splitFunForallTy (piResultTys tyConMap (primType primInfo) [nTy,aTy]))
  = case runExcept (tyNatSize tyConMap nTy) of
      Right n -> do
        shouldReduce1 <- List.orM [ pure (ultra || n == 0)
                             , shouldReduce (tfContext transformContext)
                             , isUntranslatableType_not_poly aTy
                             -- Note [Unroll shouldSplit types]
                             , pure (Maybe.isJust (shouldSplit tyConMap argTy))]
        if shouldReduce1 then
          abstractOverMissingArgs primTicks tmArgs termType transformContext
            (reduceFold (n + 1) aTy)
        else return originalTerm
      _ -> return originalTerm
  | length primArguments >= 2
  = error ("reducePrim: fold bad args" <> showPpr originalTerm)
  | otherwise
  = return originalTerm

reduceFoldrHandler :: ReducePrimHandler
reduceFoldrHandler ReducePrimContext{..}
  | (tmArgs,[aTy,bTy,nTy]) <- Either.partitionEithers primArguments
  , (_:_:Right argTy:_) <- fst (splitFunForallTy (piResultTys tyConMap (primType primInfo) [aTy,bTy,nTy]))
  = case runExcept (tyNatSize tyConMap nTy) of
      Right n -> do
        aNonRep <- isUntranslatableType_not_poly aTy
        bNonRep <- isUntranslatableType_not_poly bTy
        shouldReduce1 <- List.orM [ pure ultra
                             , shouldReduce (tfContext transformContext)
                             , pure (aNonRep || bNonRep)
                             -- Note [Unroll shouldSplit types]
                             , pure (Maybe.isJust (shouldSplit tyConMap argTy)) ]
        if shouldReduce1
          then abstractOverMissingArgs primTicks tmArgs termType transformContext
                 (reduceFoldr primInfo n aTy (not aNonRep))
          else return originalTerm
      _ -> return originalTerm
  | length primArguments >= 3
  = error ("reducePrim: foldr bad args" <> showPpr originalTerm)
  | otherwise
  = return originalTerm

reduceDFoldHandler :: ReducePrimHandler
reduceDFoldHandler ReducePrimContext{..}
  | (tmArgs,[_mTy,nTy,aTy]) <- Either.partitionEithers primArguments
  = case runExcept (tyNatSize tyConMap nTy) of
      Right n -> abstractOverMissingArgs primTicks tmArgs termType transformContext
                   (reduceDFold n aTy)
      _ -> return originalTerm
  | length primArguments >= 3
  = error ("reducePrim: dfold bad args" <> showPpr originalTerm)
  | otherwise
  = return originalTerm

reduceAppendHandler :: ReducePrimHandler
reduceAppendHandler ReducePrimContext{..}
  | (tmArgs,[nTy,aTy,mTy]) <- Either.partitionEithers primArguments
  = case (runExcept (tyNatSize tyConMap nTy), runExcept (tyNatSize tyConMap mTy)) of
      (Right n, Right m) -> do
            shouldReduce1 <- List.orM [ pure (n==0)
                                 , pure (m==0)
                                 , shouldReduce (tfContext transformContext)
                                 , isUntranslatableType_not_poly aTy
                                 -- Note [Unroll shouldSplit types]
                                 , pure (Maybe.isJust (shouldSplit tyConMap resultType)) ]
            if shouldReduce1
               then abstractOverMissingArgs primTicks tmArgs termType transformContext
                      (reduceAppend n m aTy)
               else return originalTerm
      _ -> return originalTerm
  | length primArguments >= 3
  = error ("reducePrim: ++ bad args" <> showPpr originalTerm)
  | otherwise
  = return originalTerm

reduceHeadHandler :: ReducePrimHandler
reduceHeadHandler ReducePrimContext{..}
  | (tmArgs,[nTy,aTy]) <- Either.partitionEithers primArguments
  , (Right argTy:_) <- fst (splitFunForallTy (piResultTys tyConMap (primType primInfo) [nTy,aTy]))
  = case runExcept (tyNatSize tyConMap nTy) of
      Right n -> do
        shouldReduce1 <- List.orM [ shouldReduce (tfContext transformContext)
                             , isUntranslatableType_not_poly aTy
                             -- Note [Unroll shouldSplit types]
                             , pure (Maybe.isJust (shouldSplit tyConMap argTy)) ]
        if shouldReduce1
           then abstractOverMissingArgs primTicks tmArgs termType transformContext
                  (reduceHead (n+1) aTy)
           else return originalTerm
      _ -> return originalTerm
  | length primArguments >= 2
  = error ("reducePrim: head bad args" <> showPpr originalTerm)
  | otherwise
  = return originalTerm

reduceTailHandler :: ReducePrimHandler
reduceTailHandler ReducePrimContext{..}
  | (tmArgs,[nTy,aTy]) <- Either.partitionEithers primArguments
  , (Right argTy:_) <- fst (splitFunForallTy (piResultTys tyConMap (primType primInfo) [nTy,aTy]))
  = case runExcept (tyNatSize tyConMap nTy) of
      Right n -> do
        shouldReduce1 <- List.orM [ shouldReduce (tfContext transformContext)
                             , isUntranslatableType_not_poly aTy
                             -- Note [Unroll shouldSplit types]
                             , pure (Maybe.isJust (shouldSplit tyConMap argTy)) ]
        if shouldReduce1
           then abstractOverMissingArgs primTicks tmArgs termType transformContext
                  (reduceTail (n+1) aTy)
           else return originalTerm
      _ -> return originalTerm
  | length primArguments >= 2
  = error ("reducePrim: tail bad args" <> showPpr originalTerm)
  | otherwise
  = return originalTerm

reduceLastHandler :: ReducePrimHandler
reduceLastHandler ReducePrimContext{..}
  | (tmArgs,[nTy,aTy]) <- Either.partitionEithers primArguments
  , (Right argTy:_) <- fst (splitFunForallTy (piResultTys tyConMap (primType primInfo) [nTy,aTy]))
  = case runExcept (tyNatSize tyConMap nTy) of
      Right n -> do
        shouldReduce1 <- List.orM [ shouldReduce (tfContext transformContext)
                             , isUntranslatableType_not_poly aTy
                             -- Note [Unroll shouldSplit types]
                             , pure (Maybe.isJust (shouldSplit tyConMap argTy))
                             ]
        if shouldReduce1
           then abstractOverMissingArgs primTicks tmArgs termType transformContext
                  (reduceLast (n+1) aTy)
           else return originalTerm
      _ -> return originalTerm
  | length primArguments >= 2
  = error ("reducePrim: last bad args" <> showPpr originalTerm)
  | otherwise
  = return originalTerm

reduceInitHandler :: ReducePrimHandler
reduceInitHandler ReducePrimContext{..}
  | (tmArgs,[nTy,aTy]) <- Either.partitionEithers primArguments
  , (Right argTy:_) <- fst (splitFunForallTy (piResultTys tyConMap (primType primInfo) [nTy,aTy]))
  = case runExcept (tyNatSize tyConMap nTy) of
      Right n -> do
        aNonRep <- isUntranslatableType_not_poly aTy
        shouldReduce1 <- List.orM [ shouldReduce (tfContext transformContext)
                             , pure aNonRep
                             -- Note [Unroll shouldSplit types]
                             , pure (Maybe.isJust (shouldSplit tyConMap argTy)) ]
        if shouldReduce1
           then abstractOverMissingArgs primTicks tmArgs termType transformContext
                  (reduceInit primInfo n aTy (not aNonRep))
           else return originalTerm
      _ -> return originalTerm
  | length primArguments >= 2
  = error ("reducePrim: init bad args" <> showPpr originalTerm)
  | otherwise
  = return originalTerm

reduceUnconcatHandler :: ReducePrimHandler
reduceUnconcatHandler ReducePrimContext{..}
  | (tmArgs,[nTy,mTy,aTy]) <- Either.partitionEithers primArguments
  , (_:_:Right argTy:_) <- fst (splitFunForallTy (piResultTys tyConMap (primType primInfo) [nTy,mTy,aTy]))
  = case (runExcept (tyNatSize tyConMap nTy), runExcept (tyNatSize tyConMap mTy)) of
      (Right n, Right m) -> do
        shouldReduce1 <- List.orM [ pure (m==0)
                                  , shouldReduce (tfContext transformContext)
                                  , isUntranslatableType_not_poly aTy
                                  --  Note [Unroll shouldSplit types]
                                  , pure (Maybe.isJust (shouldSplit tyConMap argTy))
                                  ]
        if shouldReduce1 then
          abstractOverMissingArgs primTicks tmArgs termType transformContext
            (reduceUnconcat primInfo n m aTy)
        else
          return originalTerm
      _ -> return originalTerm
  | length primArguments >= 3
  = error ("reducePrim: unconcat bad args" <> showPpr originalTerm)
  | otherwise
  = return originalTerm

reduceTransposeHandler :: ReducePrimHandler
reduceTransposeHandler ReducePrimContext{..}
  | (tmArgs,[mTy,nTy,aTy]) <- Either.partitionEithers primArguments
  = case (runExcept (tyNatSize tyConMap nTy), runExcept (tyNatSize tyConMap mTy)) of
      (Right n, Right 0) -> abstractOverMissingArgs primTicks tmArgs termType transformContext
                              (reduceTranspose n 0 aTy)
      _ -> return originalTerm
  | length primArguments >= 3
  = error ("reducePrim: transpose bad args" <> showPpr originalTerm)
  | otherwise
  = return originalTerm

reduceReplicateHandler :: ReducePrimHandler
reduceReplicateHandler ReducePrimContext{..}
  | (tmArgs,[nTy,aTy]) <- Either.partitionEithers primArguments
  = case runExcept (tyNatSize tyConMap nTy) of
      Right n -> do
        shouldReduce1 <- List.orM [ shouldReduce (tfContext transformContext)
                             , isUntranslatableType_not_poly aTy
                             -- Note [Unroll shouldSplit types]
                             , pure (Maybe.isJust (shouldSplit tyConMap resultType))
                             ]
        if shouldReduce1
           then abstractOverMissingArgs primTicks tmArgs termType transformContext
                  (reduceReplicate n aTy resultType)
           else return originalTerm
      _ -> return originalTerm
  | length primArguments >= 2
  = error ("reducePrim: replicate bad args" <> showPpr originalTerm)
  | otherwise
  = return originalTerm

-- replace_int :: KnownNat n => Vec n a -> Int -> a -> Vec n a
reduceReplaceIntHandler :: ReducePrimHandler
reduceReplaceIntHandler ReducePrimContext{..}
  | (tmArgs,[nTy,aTy]) <- Either.partitionEithers primArguments
  = case runExcept (tyNatSize tyConMap nTy) of
      Right n -> do
        shouldReduce1 <- List.orM [ pure ultra
                             , shouldReduce (tfContext transformContext)
                             , isUntranslatableType_not_poly aTy
                             -- Note [Unroll shouldSplit types]
                             , pure (Maybe.isJust (shouldSplit tyConMap resultType))
                             ]
        if shouldReduce1
           then abstractOverMissingArgs primTicks tmArgs termType transformContext
                  (reduceReplace_int n aTy resultType)
           else return originalTerm
      _ -> return originalTerm
  | length primArguments >= 2
  = error ("reducePrim: replace_int bad args" <> showPpr originalTerm)
  | otherwise
  = return originalTerm

reduceIndexIntHandler :: ReducePrimHandler
reduceIndexIntHandler ReducePrimContext{..}
  | (tmArgs,[nTy,aTy]) <- Either.partitionEithers primArguments
  , (_:Right argTy:_) <- fst (splitFunForallTy (piResultTys tyConMap (primType primInfo) [nTy,aTy]))
  = case runExcept (tyNatSize tyConMap nTy) of
      Right n -> do
        shouldReduce1 <- List.orM [ pure ultra
                             , shouldReduce (tfContext transformContext)
                             , isUntranslatableType_not_poly aTy
                             -- Note [Unroll shouldSplit types]
                             , pure (Maybe.isJust (shouldSplit tyConMap argTy)) ]
        if shouldReduce1
           then abstractOverMissingArgs primTicks tmArgs termType transformContext
                  (reduceIndex_int n aTy)
           else return originalTerm
      _ -> return originalTerm
  | length primArguments >= 2
  = error ("reducePrim: index_int bad args" <> showPpr originalTerm)
  | otherwise
  = return originalTerm

reduceImapHandler :: ReducePrimHandler
reduceImapHandler ReducePrimContext{..}
  | (tmArgs,[nTy,argElTy,resElTy]) <- Either.partitionEithers primArguments
  , TyConApp vecTcNm _ <- resultTypeView
  , let argTy = mkTyConApp vecTcNm [nTy,argElTy]
  = case runExcept (tyNatSize tyConMap nTy) of
      Right n -> do
        shouldReduce1 <- List.orM [ pure (ultra || n < 2)
                             , shouldReduce (tfContext transformContext)
                             , List.anyM isUntranslatableType_not_poly [argElTy,resElTy]
                             -- Note [Unroll shouldSplit types]
                             , pure (any (Maybe.isJust . shouldSplit tyConMap)
                                         [argTy,resultType]) ]
        if shouldReduce1
           then abstractOverMissingArgs primTicks tmArgs termType transformContext
                  (reduceImap n argElTy resElTy)
           else return originalTerm
      _ -> return originalTerm
  | length primArguments >= 3
  = error ("reducePrim: imap bad args" <> showPpr originalTerm)
  | otherwise
  = return originalTerm

reduceIterateIHandler :: ReducePrimHandler
reduceIterateIHandler ReducePrimContext{..}
  | (tmArgs,[nTy,aTy]) <- Either.partitionEithers primArguments
  = case runExcept (tyNatSize tyConMap nTy) of
      Right n -> do
        shouldReduce1 <- List.orM
          [ pure (ultra || n < 2)
          , shouldReduce (tfContext transformContext)
          , isUntranslatableType_not_poly aTy
          -- Note [Unroll shouldSplit types]
          , pure (Maybe.isJust (shouldSplit tyConMap resultType)) ]

        if shouldReduce1 then
          abstractOverMissingArgs primTicks tmArgs termType transformContext
            (reduceIterateI n aTy resultType)
        else
          return originalTerm
      _ -> return originalTerm
  | length primArguments >= 2
  = error ("reducePrim: iterateI bad args" <> showPpr originalTerm)
  | otherwise
  = return originalTerm

reduceDTFoldHandler :: ReducePrimHandler
reduceDTFoldHandler ReducePrimContext{..}
  | (tmArgs,[_mTy,nTy,aTy]) <- Either.partitionEithers primArguments
  = case runExcept (tyNatSize tyConMap nTy) of
      Right n -> abstractOverMissingArgs primTicks tmArgs termType transformContext
                   (reduceDTFold n aTy)
      _ -> return originalTerm
  | length primArguments >= 3
  = error ("reducePrim: dtfold bad args" <> showPpr originalTerm)
  | otherwise
  = return originalTerm

reduceReverseHandler :: ReducePrimHandler
reduceReverseHandler ReducePrimContext{..}
  | ultra
  , (tmArgs,[nTy,aTy]) <- Either.partitionEithers primArguments
  , Right n <- runExcept (tyNatSize tyConMap nTy)
  = abstractOverMissingArgs primTicks tmArgs termType transformContext
      (reduceReverse n aTy)
  | otherwise
  = return originalTerm

reduceTDFoldHandler :: ReducePrimHandler
reduceTDFoldHandler ReducePrimContext{..}
  | (tmArgs,[_mTy,nTy,aTy]) <- Either.partitionEithers primArguments
  = case runExcept (tyNatSize tyConMap nTy) of
      Right n -> abstractOverMissingArgs primTicks tmArgs termType transformContext
                   (reduceTFold n aTy)
      _ -> return originalTerm
  | length primArguments >= 3
  = error ("reducePrim: tdfold bad args" <> showPpr originalTerm)
  | otherwise
  = return originalTerm

reduceTReplicateHandler :: ReducePrimHandler
reduceTReplicateHandler ReducePrimContext{..}
  | (tmArgs,[nTy,aTy]) <- Either.partitionEithers primArguments
  = case runExcept (tyNatSize tyConMap nTy) of
      Right n -> do
        shouldReduce1 <- List.orM [ shouldReduce (tfContext transformContext)
                             , isUntranslatableType False aTy ]
        if shouldReduce1
           then abstractOverMissingArgs primTicks tmArgs termType transformContext
                  (reduceTReplicate n aTy resultType)
           else return originalTerm
      _ -> return originalTerm
  | length primArguments >= 2
  = error ("reducePrim: treplicate bad args" <> showPpr originalTerm)
  | otherwise
  = return originalTerm

reduceSplitHandler :: ReducePrimHandler
reduceSplitHandler ReducePrimContext{..}
  | (tmArgs,[nTy,mTy]) <- Either.partitionEithers primArguments
  = case (runExcept (tyNatSize tyConMap nTy), runExcept (tyNatSize tyConMap mTy), resultTypeView) of
      (Right n, Right m, TyConApp tupTcNm [lTy,rTy])
        -- XXX: This transformation is optimistic: it will return a defined value
        --      even if the input is a bottom, if one of its results is zero width.
        | n == 0
        , Just zeroWidthR <- zeroWidthTypeElem tyConMap (normalizeType tyConMap rTy)
        -> abstractOverMissingArgs primTicks tmArgs termType transformContext $
            \(_kn :: Term) bvArg (_ctx :: TransformContext) -> do
              let tup = mkApps (Data tupDc)
                           [Right lTy
                           ,Right rTy
                           ,Left  bvArg
                           ,Left  zeroWidthR
                           ]

              (changed (mkTicks tup primTicks) :: NormalizeSession Term)
        | m == 0
        , Just zeroWidthL <- zeroWidthTypeElem tyConMap (normalizeType tyConMap lTy)
        -> abstractOverMissingArgs primTicks tmArgs termType transformContext $
            \(_kn :: Term) bvArg (_ctx :: TransformContext) -> do
              let tup = mkApps (Data tupDc)
                           [Right lTy
                           ,Right rTy
                           ,Left  zeroWidthL
                           ,Left  bvArg
                           ]

              (changed (mkTicks tup primTicks) :: NormalizeSession Term)
       where
        tupDc = fromMaybe (error "reducePrim: failed to create tup DC") $ do
                tupTc <- UniqMap.lookup tupTcNm tyConMap
                listToMaybe (tyConDataCons tupTc)
      _ -> return originalTerm
  | length primArguments >= 3
  = error ("reducePrim: split# bad args" <> showPpr originalTerm)
  | otherwise
  = return originalTerm

reduceEqHandler :: ReducePrimHandler
reduceEqHandler ReducePrimContext{..}
  | (tmArgs,[nTy]) <- Either.partitionEithers primArguments
  , Right 0 <- runExcept (tyNatSize tyConMap nTy)
  , TyConApp boolTcNm [] <- resultTypeView
  = abstractOverMissingArgs primTicks tmArgs termType transformContext $
      \(_kn :: Term) (_l :: Term) (_r :: Term) (_ctx :: TransformContext) ->
        let trueDc = fromMaybe (error "reducePrim: failed to create True DC") $ do
              boolTc <- UniqMap.lookup boolTcNm tyConMap
              [_falseDc,dc] <- pure (tyConDataCons boolTc)
              return dc
        in (changed (Data trueDc) :: NormalizeSession Term)
  | otherwise
  = return originalTerm

isUntranslatableType_not_poly :: Type -> NormalizeSession Bool
isUntranslatableType_not_poly t = do
  u <- isUntranslatableType False t
  if u
     then return (null $ Lens.toListOf typeFreeVars t)
     else return False

class AbstractOverMissingArgs a where
  -- | Abstract over a primitive until it is saturated
  abstractOverMissingArgs ::
    HasCallStack =>
    -- | Ticks originally tagged to the applied primitive
    [TickInfo] ->
    -- | Available arguments
    [Term] ->
    -- | The type of the expression containing the applied primitive
    Type ->
    -- | The context in which reducePrim was called
    TransformContext ->
    a ->
    NormalizeSession Term

instance AbstractOverMissingArgs (TransformContext -> NormalizeSession Term) where
  abstractOverMissingArgs ticks args _ is f = (`mkTmApps` args) <$> (`mkTicks` ticks) <$> f is

instance AbstractOverMissingArgs a => AbstractOverMissingArgs (Term -> a) where
  abstractOverMissingArgs ticks (t:ts) ty ctx f = abstractOverMissingArgs ticks ts ty ctx (f t)
  abstractOverMissingArgs ticks []     (tyView -> FunTy argTy resTy) (TransformContext is0 ctx) f = do
     newId <- mkInternalVar is0 "arg" argTy
     let ctx1 = TransformContext (extendInScopeSet is0 newId) (LamBody newId : ctx)
     Lam newId <$> abstractOverMissingArgs ticks [] resTy ctx1 (f (Var newId))
  abstractOverMissingArgs _ _ ty _ _ = error ("not a funty: " <> showPpr ty)
