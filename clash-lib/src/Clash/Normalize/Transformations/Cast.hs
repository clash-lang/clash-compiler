{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE NondecreasingIndentation #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

module Clash.Normalize.Transformations.Cast
  ( argCastSpec
  , argCastSpecWorker
  , caseCast
  , caseCastWorker
  , elimCastCast
  , elimCastCastWorker
  , letCast
  , letCastWorker
  , splitCastWork
  , splitCastWorkWorker
  ) where

import Control.Exception (throw)
import qualified Control.Lens as Lens
import Control.Monad.Writer (listen)
import Data.Either (lefts)
import qualified Data.Monoid as Monoid (Any(..))
import GHC.Stack (HasCallStack)

import Clash.Core.Name (nameOcc)
import Clash.Core.Pretty (showPpr)
import Clash.Core.Term
  (Bind(..), LetBinding, PrimInfo(..), Term(..), bindToList, collectArgs,
   collectArgsTicks, collectTicks, mkTicks, stripTicks)
import Clash.Core.TermInfo (isCast)
import Clash.Core.Type (Type)
import Clash.Core.Util (castEqType, undefinedPrims, undefinedXPrims)
import qualified Clash.Normalize.Primitives as NP (undefined, undefinedX)
import Clash.Core.Var (isGlobalId, varName)
import Clash.Core.VarEnv (InScopeSet, extendInScopeSetList)
import Clash.Normalize.Transformations.Specialize (specialize)
import Clash.Normalize.Types (NormalizeSession)
import Clash.Rewrite.StrategyDSL
  (Transformation, onApp, onCast, onLet, toTransformation)
import Clash.Driver.Types (DebugOpts(..))
import Clash.Rewrite.Types
  (TransformContext(..), bindings, curFun, debugOpts, keepCasts, tcCache, workFreeBinders)
import Clash.Rewrite.Util
  ( changed, isRepresentationPreservingCast, isUntranslatableType, mkArgName
  , mkDerivedName, mkTmBinderFor)
import Clash.Rewrite.WorkFree (isWorkFree)
import Clash.Util (ClashException(..), curLoc)

-- | Push cast over an argument to a function into that function
--
-- This is done by specializing on the casted argument.
-- Example:
-- @
--   y = f (cast a)
--     where f x = g x
-- @
-- transforms to:
-- @
--   y = f' a
--     where f' x' = (\\x -> g x) (cast x')
-- @
--
-- The reason d'etre for this transformation is that we hope to end up with
-- and expression where two casts are "back-to-back" after which we can
-- eliminate them in 'elimCastCast'.
argCastSpec :: Transformation
argCastSpec = toTransformation "argCastSpec" (onApp 'argCastSpecWorker)

-- | The 'App' handler of 'argCastSpec'.
argCastSpecWorker
  :: HasCallStack
  => TransformContext -> Term -> Term -> Term -> NormalizeSession Term
argCastSpecWorker ctx@(TransformContext is0 _) node f (collectTicks -> (Cast e' t1 t2, ticks))
 -- Don't specialise when the arguments are casts-of-casts, these
 -- casts-of-casts will be eliminated by 'elimCastCast' during the
 -- normalization of the "current" function. We thus prevent the unnecessary
 -- introduction of a specialized version of 'f'.
 | not (isCast e')
 -- We can only push casts into global binders
 , (Var g, gArgs) <- collectArgs f
 , isGlobalId g = do
  tcm <- Lens.view tcCache
  keep <- Lens.view keepCasts
  if not keep then specialize ctx node else do
  -- A cast is left alone when 'elimCastCast' drops it or when netlist
  -- generation ignores it. Specializing on it would create a copy of the
  -- function for every combination of casts on its arguments.
  leave <- if castEqType tcm t1 t2
             then pure True
             else isRepresentationPreservingCast t1 t2
  if leave then return node else do
  bndrs <- Lens.use bindings
  isWorkFree workFreeBinders bndrs e' >>= \case
    True -> specialize ctx node
    False -> do
      nonRep <- isUntranslatableType False t1
      if nonRep then
        -- A let-binding with a non-representable type would immediately be
        -- inlined again by 'inlineOrLiftNonRep'; specialize directly instead.
        specialize ctx node
      else do
        -- Bind the work to a new binder, so we only specialize on a
        -- work-free cast of a variable reference. A later pass then
        -- specializes on @f (cast x)@ while the work is shared through the
        -- let-binding.
        xName <- mkArgName ctx (Var g) (length (lefts gArgs))
        x <- mkTmBinderFor is0 tcm xName e'
        changed (Let (NonRec x (mkTicks e' ticks)) (App f (Cast (Var x) t1 t2)))
argCastSpecWorker _ctx node _function _argument = return node
{-# SCC argCastSpecWorker #-}

-- | Push a cast over a case into it's alternatives.
caseCast :: Transformation
caseCast = toTransformation "caseCast" (onCast 'caseCastWorker)

-- | The 'Cast' handler of 'caseCast'.
caseCastWorker
  :: HasCallStack
  => TransformContext -> Term -> Term -> Type -> Type -> NormalizeSession Term
caseCastWorker _ctx _node (collectTicks -> (Case subj _ty alts, ticks)) ty1 ty2 = do
  let alts' = map (\(p,e) -> (p, Cast e ty1 ty2)) alts
  changed (mkTicks (Case subj ty2 alts') ticks)
caseCastWorker _ctx node _body _fromType _toType = return node
{-# SCC caseCastWorker #-}

-- | Eliminate or merge two back to back casts, and eliminate casts between
-- equal types:
--
-- @
--   (e ▷ A ~ B) ▷ B ~ A  ==> e
--   (e ▷ A ~ B) ▷ B ~ C  ==> e ▷ A ~ C
--   e ▷ A ~ A            ==> e
-- @
--
-- Type equality is 'castEqType', see Note [Cast-equality oracle].
elimCastCast :: Transformation
elimCastCast = toTransformation "elimCastCast" (onCast 'elimCastCastWorker)

-- | The 'Cast' handler of 'elimCastCast'.
elimCastCastWorker
  :: HasCallStack
  => TransformContext -> Term -> Term -> Type -> Type -> NormalizeSession Term
elimCastCastWorker _ctx node (collectTicks -> (Cast e tyA tyB, ticks)) tyB' tyC = do
  tcm <- Lens.view tcCache
  if castEqType tcm tyB tyB' then
    if castEqType tcm tyA tyC
      then changed (mkTicks e ticks)
      else changed (Cast (mkTicks e ticks) tyA tyC)
  else do
    -- The types come from typed GHC Core, so the oracle can be at fault, e.g.
    -- on a stuck type family. Only fail when checking invariants.
    opts <- Lens.view debugOpts
    if dbg_invariants opts then throwError else return node
 where
  throwError = do
    (nm,sp) <- Lens.use curFun
    throw (ClashException sp ($(curLoc) ++ showPpr nm
            ++ ": Found 2 nested casts whose types don't line up:\n"
            ++ showPpr node)
          Nothing)

-- A cast of an undefined value is an undefined value at the target type.
elimCastCastWorker _ctx _node (collectArgsTicks -> (Prim p, _, ticks)) _tyA tyB
  | primName p `elem` undefinedXPrims
  = changed (mkTicks (TyApp (Prim NP.undefinedX) tyB) ticks)
  | primName p `elem` undefinedPrims
  = changed (mkTicks (TyApp (Prim NP.undefined) tyB) ticks)

elimCastCastWorker _ctx node e tyA tyB = do
  tcm <- Lens.view tcCache
  if castEqType tcm tyA tyB then changed e else return node
{-# SCC elimCastCastWorker #-}

-- | Push a cast over a Let into it's body
letCast :: Transformation
letCast = toTransformation "letCast" (onCast 'letCastWorker)

-- | The 'Cast' handler of 'letCast'.
letCastWorker
  :: HasCallStack
  => TransformContext -> Term -> Term -> Type -> Type -> NormalizeSession Term
letCastWorker _ctx _node (collectTicks -> (Let binds body, ticks)) ty1 ty2 =
  changed $ mkTicks (Let binds (Cast body ty1 ty2)) ticks
letCastWorker _ctx node _body _fromType _toType = return node
{-# SCC letCastWorker #-}

-- | Make a cast work-free by splitting the work of to a separate binding
--
-- @
-- let x = cast (f a b)
-- ==>
-- let x  = cast x'
--     x' = f a b
-- @
splitCastWork :: Transformation
splitCastWork = toTransformation "splitCastWork" (onLet 'splitCastWorkWorker)

-- | The 'Let' handler of 'splitCastWork'.
splitCastWorkWorker
  :: HasCallStack
  => TransformContext -> Term -> Bind Term -> Term -> NormalizeSession Term
splitCastWorkWorker ctx@(TransformContext is0 _) node bind body = do
  -- The new binders derive their name (and, unless it collides with the
  -- in-scope set, their unique!) from the closest let-binder, which is one
  -- of the binders of this letrec: make sure they are all in scope.
  let vs = bindToList bind
      is1 = extendInScopeSetList is0 (map fst vs)
  (vss', Monoid.getAny -> hasChanged) <-
    listen (mapM (splitCastLetBinding is1) vs)
  let vs' = concat vss'
  if hasChanged then changed (Letrec vs' body)
                else return node
 where
  splitCastLetBinding
    :: InScopeSet
    -> LetBinding
    -> NormalizeSession [LetBinding]
  splitCastLetBinding isN x@(nm, e) = case stripTicks e of
    Cast (Var {}) _ _  -> return [x]  -- already work-free
    Cast (Cast {}) _ _ -> return [x]  -- casts will be eliminated
    Cast e0 ty1 ty2 -> do
      -- Netlist generation ignores a cast between types with the same
      -- representation, so the cast can stay where it is.
      keep <- Lens.view keepCasts
      noop <- if keep then isRepresentationPreservingCast ty1 ty2 else pure False
      if noop then return [x] else do
      tcm <- Lens.view tcCache
      nm' <- mkTmBinderFor isN tcm (mkDerivedName ctx (nameOcc $ varName nm)) e0
      changed [(nm',e0)
              ,(nm, Cast (Var nm') ty1 ty2)
              ]
    _ -> return [x]
{-# SCC splitCastWorkWorker #-}
