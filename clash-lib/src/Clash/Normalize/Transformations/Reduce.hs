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
import qualified Control.Monad as Monad
import Control.Monad.Trans.Except (runExcept)
import Control.Monad.Writer (listen)
import qualified Data.Either as Either
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HashMap
import qualified Data.List.Extra as List
import qualified Data.Maybe as Maybe
import Data.Maybe (fromMaybe, listToMaybe)
import qualified Data.Monoid as Monoid (Any(..))
import Data.Text (Text)
import GHC.Stack (HasCallStack)

import Clash.Core.DataCon (DataCon(..))
import Clash.Core.FreeVars (typeFreeVars)
import Clash.Core.HasType
import Clash.Core.Literal (Literal(..))
import Clash.Core.Name (nameOcc)
import Clash.Core.Pretty (showPpr)
import Clash.Core.Subst (Subst, extendIdSubst, substTm)
import Clash.Core.Term
  ( CoreContext(..), LetBinding, Pat(..), PrimInfo(..), Term(..), TickInfo(..)
  , WorkInfo(..), collectArgs, collectArgsTicks, mkApps, mkTicks, mkTmApps)
import Clash.Core.TyCon (TyCon(..), TyConMap, tyConDataCons)
import Clash.Core.Type
  (Type, TypeView(..), mkTyConApp, splitFunForallTy, tyView, coreView, normalizeType)
import Clash.Core.Util
  ( dataConInstArgTysE, mkInternalVar, mkVec, mkWildValBinder, shouldSplit
  , tyNatSize)
import Clash.Core.VarEnv (extendInScopeSet)
import qualified Clash.Data.UniqMap as UniqMap
import Clash.Normalize.PrimitiveReductions
import Clash.Normalize.Transformations.Case (dataToTagNames)
import Clash.Normalize.Transformations.Specialize (zeroWidthTypeElem)
import Clash.Normalize.Types (NormalizeSession)
import Clash.Normalize.Util (shouldReduce)
import Clash.Rewrite.StrategyDSL (Transformation, onApp, toTransformation)
import Clash.Rewrite.Types (TransformContext(..), tcCache, normalizeUltra)
import Clash.Rewrite.Util (changed, evalPrim, isUntranslatableType, setChanged)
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
reduceConstWorker ctx e _appFunction _appArgument = evalPrim ctx e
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
            ultraArg <- Lens.view normalizeUltra
            -- The result of a primitive can be a (polymorphic) function that is
            -- applied to further arguments. These don't concern the handlers.
            let
              primArity = length (fst (splitFunForallTy (primType p)))
              (primArgs, extraArgs) = splitAt primArity args
              (primApp, primAppTy, primResTy)
                | null extraArgs = (e, eTy, resTy)
                | otherwise =
                    let app = mkApps (mkTicks (Prim p) ticks) primArgs
                        appTy = inferCoreTypeOf tcm app
                     in (app, appTy, snd (splitFunForallTy appTy))
            (primApp1, Monoid.getAny -> isReduced) <- listen $ handler ReducePrimContext
              { transformContext = c
              , originalTerm = primApp
              , primInfo = p
              , primArguments = primArgs
              , primTicks = ticks
              , tyConMap = tcm
              , ultra = ultraArg
              , termType = primAppTy
              , resultType = primResTy
              , resultTypeView = tyView (coreView tcm primResTy)
              }
            return (if isReduced then mkApps primApp1 extraArgs else e)

reducePrimWorker _ e _ _ = return e
{-# SCC reducePrimWorker #-}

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
reducePrimImpls = HashMap.fromList $
  [ (name, reduceDataToTagHandler) | name <- dataToTagNames ] ++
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
  , ($(textNameLit 'Clash.Sized.Vector.concat), reduceRearrangeHandler keepOrder)
  , ($(textNameLit 'Clash.Sized.Vector.rotateLeftS), reduceRearrangeHandler rotateLeftOrder)
  , ($(textNameLit 'Clash.Sized.Vector.rotateRightS), reduceRearrangeHandler rotateRightOrder)
  , ($(textNameLit 'Clash.Sized.Vector.select), reduceRearrangeHandler selectOrder)
  , ($(textNameLit 'Clash.Sized.Vector.splitAt), reduceRearrangeHandler keepOrder)
  , ($(textNameLit 'Clash.Sized.RTree.textract), reduceRearrangeHandler keepOrder)
  , ($(textNameLit 'Clash.Sized.RTree.tsplit), reduceRearrangeHandler keepOrder)
  , ($(textNameLit 'Clash.Sized.RTree.tdfold), reduceTDFoldHandler)
  , ($(textNameLit 'Clash.Sized.RTree.treplicate), reduceTReplicateHandler)
  , ($(textNameLit 'Clash.Sized.Internal.BitVector.split#), reduceSplitHandler)
  , ($(textNameLit 'Clash.Sized.Internal.BitVector.eq#), reduceEqHandler)
  ]

-- | Turn @dataToTag# x@ into a case-expression on @x@ if @x@ has no hardware
-- representation. The transformations that remove such values only look at the
-- subjects of case-expressions.
reduceDataToTagHandler :: ReducePrimHandler
reduceDataToTagHandler ReducePrimContext{..}
  | [x] <- Either.lefts primArguments
  , let xTy = coreView tyConMap (inferCoreTypeOf tyConMap x)
  , TyConApp tcNm tyArgs <- tyView xTy
  , Just (tyConDataCons -> dcs@(_:_)) <- UniqMap.lookup tcNm tyConMap
  = do
    nonRep <- isUntranslatableType_not_poly xTy
    let fieldTysM = traverse (\dc -> dataConInstArgTysE is0 tyConMap dc tyArgs) dcs
    case Monad.guard nonRep *> fieldTysM of
      Just fieldTys -> do
        alts <- Monad.zipWithM tagAlt dcs fieldTys
        changed (mkTicks (Case x resultType alts) primTicks)
      Nothing -> return originalTerm
  | otherwise
  = return originalTerm
 where
  is0 = tfInScope transformContext

  tagAlt dc fieldTys = do
    wilds <- mapM (mkWildValBinder is0) fieldTys
    let tag = Literal (IntLiteral (toInteger (dcTag dc - 1)))
    pure (DataPat dc (dcExtTyVars dc) wilds, tag)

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
        shouldReduce1 <- List.orM [ pure (ultra || n < 2)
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
reduceTransposeHandler context@ReducePrimContext{..}
  | (tmArgs,[mTy,nTy,aTy]) <- Either.partitionEithers primArguments
  = case (runExcept (tyNatSize tyConMap nTy), runExcept (tyNatSize tyConMap mTy)) of
      (Right n, Right 0) -> abstractOverMissingArgs primTicks tmArgs termType transformContext
                              (reduceTranspose n 0 aTy)
      _ -> reduceRearrangeHandler transposeOrder context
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
reduceReverseHandler context@ReducePrimContext{..}
  | ultra
  , (tmArgs,[nTy,aTy]) <- Either.partitionEithers primArguments
  , Right n <- runExcept (tyNatSize tyConMap nTy)
  = abstractOverMissingArgs primTicks tmArgs termType transformContext
      (reduceReverse n aTy)
  | otherwise
  = reduceRearrangeHandler reverseOrder context

-- | Reduce a primitive that only selects or reorders the elements of a
-- 'Clash.Sized.Vector.Vec' or 'Clash.Sized.RTree.RTree', if these are not
-- representable or the result has to be constant. See 'reduceRearrange'.
reduceRearrangeHandler
  :: ([Integer] -> [Integer])
  -- ^ Position in the argument of each element of the result, given the numbers
  -- among the type arguments of the primitive
  -> ReducePrimHandler
reduceRearrangeHandler order ReducePrimContext{..}
  | (declaredArgs, declaredResTy) <- splitFunForallTy (primType primInfo)
  , length declaredArgs == length primArguments
  , [(declaredArgTy, arg)] <-
      [ (ty, arg) | (Right ty, Left arg) <- zip declaredArgs primArguments, isContainer ty ]
  -- All type arguments but one, the element type, are numbers
  , ([_], sizes) <-
      Either.partitionEithers [ runExcept (tyNatSize tyConMap ty) | Right ty <- primArguments ]
  = do
    nonRep <- isUntranslatableType_not_poly (inferCoreTypeOf tyConMap arg)
    constant <- shouldReduce (tfContext transformContext)
    let unknown = unknownParts declaredArgTy arg
    -- Selecting the elements makes copies of the unknown parts. So leave vectors
    -- of which all constructors are known to the evaluator, and first reduce the
    -- primitives in the argument.
    if constant || (nonRep && not (null unknown) && not (any isReducible unknown))
       then (`mkTicks` primTicks) <$>
              reduceRearrange (order sizes) declaredArgTy declaredResTy termType arg
                transformContext
       else return originalTerm
  | otherwise
  = return originalTerm
 where
  isContainer ty = case tyView ty of
    TyConApp tcNm [_, _] ->
      nameOcc tcNm `elem` [vecTcName, $(textNameLit ''Clash.Sized.RTree.RTree)]
    _ -> False

  -- The parts of a term of which the constructor is not known. Does not look
  -- inside trees, because the result of 'textract' is not the subject of a
  -- case-expression, so the evaluator does not get to see it.
  unknownParts ty e
    | not (isContainer ty) = []
    | Let _ body <- e = unknownParts ty body
    | Tick _ e1 <- e = unknownParts ty e1
    | (Data _, Either.lefts -> _co : args) <- collectArgs e
    , TyConApp (nameOcc -> tcNm) [_, elTy] <- tyView ty
    , tcNm == vecTcName
    = concat (zipWith unknownParts [elTy, ty] args)
    | otherwise = [e]

  isReducible e = case collectArgs e of
    (Prim p, _) -> HashMap.member (primName p) reducePrimImpls
    _ -> False

-- | Positions for 'reduceRearrangeHandler'. The numbers are in the order of the
-- type arguments of the primitive.
keepOrder, reverseOrder, rotateLeftOrder, rotateRightOrder, selectOrder, transposeOrder
  :: [Integer] -> [Integer]
keepOrder _ = [0 ..]
reverseOrder sizes = [ n - 1 - i | [n] <- [sizes], i <- [0 ..] ]
rotateLeftOrder sizes = [ (i + d) `mod` n | [n, d] <- [sizes], i <- [0 ..] ]
rotateRightOrder sizes = [ (i - d) `mod` n | [n, d] <- [sizes], i <- [0 ..] ]
selectOrder sizes = [ f + i * s | [_i, s, _n, f] <- [sizes], i <- [0 ..] ]
transposeOrder sizes =
  [ row * n + column | [n, m] <- [sizes], column <- [0 .. n - 1], row <- [0 .. m - 1] ]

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
