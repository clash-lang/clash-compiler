{-|
  Copyright  :  (C) 2015-2016, University of Twente,
                    2021-2024,2026, QBayLogic B.V.
                    2022,      LumiGuide Fietsdetectie B.V.
  License    :  BSD2 (see the file LICENSE)
  Maintainer :  QBayLogic B.V. <devops@qbaylogic.com>

  The 'disjointExpressionConsolidation' transformation lifts applications of
  global binders out of alternatives of case-statements.

  e.g. It converts:

  > case x of
  >   A -> f 3 y
  >   B -> f x x
  >   C -> h x

  into:

  > let f_arg0 = case x of {A -> 3; B -> x}
  >     f_arg1 = case x of {A -> y; B -> x}
  >     f_out  = f f_arg0 f_arg1
  > in  case x of
  >       A -> f_out
  >       B -> f_out
  >       C -> h x
-}

{-# LANGUAGE CPP #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecursiveDo #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE MagicHash #-}

--{-# OPTIONS_GHC -ddump-splices #-}

module Clash.Normalize.Transformations.DEC
  ( disjointExpressionConsolidation
  , disjointExpressionConsolidationWorker
  ) where

import qualified Control.Lens as Lens
import qualified Control.Monad as Monad
import Control.Monad.Extra (andM)
import Control.Monad.State.Strict (State)
import qualified Control.Monad.State.Strict as State
import Data.Bifunctor (first, second)
import Data.Bits ((.&.), complement)
import Data.Coerce (coerce)
import qualified Data.Either as Either
import qualified Data.Foldable as Foldable
import qualified Data.Graph as Graph
import Data.HashSet (HashSet)
import qualified Data.HashSet as HashSet
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as IntMap
import qualified Data.List as List
import qualified Data.List.Extra as List
import qualified Data.Map.Strict as Map
import qualified Data.Maybe as Maybe
import Data.Monoid (All(..))
import qualified Data.Text as Text
import Data.Text.Extra (showt)
import GHC.Stack (HasCallStack)
import qualified Language.Haskell.TH as TH

import GHC.Core.Make (chunkify, mkChunkified)

import GHC.Settings.Constants (mAX_TUPLE_SIZE)

-- internal
import Clash.Core.DataCon (DataCon, dcArgTys, dcExtTyVars)
import Clash.Core.EqSolver (typeEq)
import Clash.Core.Evaluator.Types  (whnf')
import Clash.Core.FreeVars
  (termFreeVars', typeFreeVars', localVarsDoNotOccurIn)
import Clash.Core.HasType
import Clash.Core.Literal (Literal(..))
import Clash.Core.Name (OccName, nameOcc)
import Clash.Core.Pretty (showPpr)
import Clash.Core.Subst (extendIdSubstList, mkSubst, substTm)
import Clash.Core.Term
  ( Alt, LetBinding, Pat(..), PrimInfo(..), Term(..), TickInfo(..)
  , Bind (..), bindToList, bindView, collectArgs, collectArgsTicks, mkApps, mkTicks, patIds, stripTicks)
import Clash.Core.TyCon (TyConMap, TyConName, tyConDataCons)
import Clash.Core.Type
  ( Type, TypeView (..), coreView, isPolyFunTy, mkTyConApp, splitFunForallTy
  , tyView)
import Clash.Core.Util
  (containsClockOrReset, mkInternalVar, mkSelectorCase, sccLetBindings)
import Clash.Core.Var (Id, Var, isGlobalId, varName)
import Clash.Core.VarEnv
  ( InScopeSet, elemInScopeSet, extendInScopeSet, extendInScopeSetList
  , notElemInScopeSet, unionInScope, uniqAway)
import qualified Clash.Data.UniqMap as UniqMap
import qualified Clash.Normalize.Primitives as NP
import Clash.Normalize.Transformations.Letrec (deadCode)
import Clash.Normalize.Types (NormalizeSession)
import Clash.Rewrite.Combinators (bottomupR)
import Clash.Rewrite.StrategyDSL (Transformation, onCase, toTransformation)
import Clash.Rewrite.StrategyDSL.TH (asRewriteQ)
import Clash.Rewrite.Types
import Clash.Rewrite.Util
  (changed, isFromInt, isUntranslatable, isUntranslatableType)
import Clash.Rewrite.WorkFree (isConstant, isWorkFree)
import Clash.Util (MonadUnique, curLoc)
import Clash.Util.Supply (splitSupply)

-- primitives
import qualified Clash.Sized.Internal.BitVector
import qualified Clash.Sized.Internal.Index
import qualified Clash.Sized.Internal.Signed
import qualified Clash.Sized.Internal.Unsigned
import qualified GHC.Base
import qualified GHC.Classes
import qualified GHC.Num.Integer
import qualified GHC.Num.Natural
import qualified GHC.Prim

-- | This transformation lifts applications of global binders out of
-- alternatives of case-statements.
--
-- e.g. It converts:
--
-- @
-- case x of
--   A -> f 3 y
--   B -> f x x
--   C -> h x
-- @
--
-- into:
--
-- @
-- let f_arg0 = case x of {A -> 3; B -> x}
--     f_arg1 = case x of {A -> y; B -> x}
--     f_out  = f f_arg0 f_arg1
-- in  case x of
--       A -> f_out
--       B -> f_out
--       C -> h x
-- @
--
-- Though that's a lie. It actually converts it into:
--
-- @
-- let f_tupIn = case x of {A -> (3,y); B -> (x,x)}
--     f_arg0  = case f_tupIn of (l,_) -> l
--     f_arg1  = case f_tupIn of (_,r) -> r
--     f_out   = f f_arg0 f_arg1
-- in  case x of
--       A -> f_out
--       B -> f_out
--       C -> h x
-- @
--
-- In order to share the expression that's in the subject of the case expression,
-- and to share the /decoder/ circuit that logic synthesis will create to map the
-- bits of the subject expression to the bits needed to make the selection in the
-- multiplexer.
disjointExpressionConsolidation :: Transformation
disjointExpressionConsolidation =
  toTransformation "DEC" (onCase 'disjointExpressionConsolidationWorker)

-- | The 'Case' handler of 'disjointExpressionConsolidation'.
disjointExpressionConsolidationWorker
  :: HasCallStack
  => TransformContext -> Term -> Term -> Type -> [Alt] -> NormalizeSession Term
disjointExpressionConsolidationWorker ctx@(TransformContext isCtx _) e scrut altsTy alts@(_:_:_) = do
    -- Collect all (the applications of) global binders (and certain primitives)
    -- that would be interesting to share out of the case-alternatives.
    (_,isCollected,collected) <- collectGlobals isCtx [] [] e
    tcm <- Lens.view tcCache
    -- Lift those that are used at most once in every (nested) branch.
    let disJoint = filter (canLift tcm) collected
    bndrs <- Lens.use bindings
    -- Every case-expression that selects an argument gets a copy of the subject.
    -- If the argument is a function, that copy can end up in a place that is
    -- built more than once, e.g. for every element of a `map`. So bind a subject
    -- that does work first, after which DEC is applied again.
    bindScrut <- andM
      [ pure (not (null disJoint))
      , not <$> isWorkFree workFreeBinders tcm bndrs scrut
      , not <$> isUntranslatable False scrut ]
    -- Recursive let-bindings get a copy for every lifted function that uses
    -- them, so move them out of the alternatives first as well.
    let (floated,e1) = floatRecursiveLets isCollected e
    if | bindScrut -> do
          let scrutTy = inferCoreTypeOf tcm scrut
          scrutId <- mkInternalVar isCollected "case_scrut" scrutTy
          changed (Let (NonRec scrutId scrut) (Case (Var scrutId) altsTy alts))
       | not (null disJoint), not (null floated) ->
          changed (Let (Rec floated) e1)
       | otherwise ->
          liftDisjoint tcm isCollected disJoint
  where
    liftDisjoint tcm isCollected disJoint =
      if null disJoint
       then return e
       else do
         -- Create let-binders for all of the lifted expressions
         --
         -- NB: Because we will be substituting under binders we use the collected
         -- inScopeSet, isCollected, which also contains all the binders
         -- created inside all of the alternatives. With this inScopeSet, we
         -- ensure that the let-bindings we create here won't be accidentally
         -- captured by binders inside the case-alternatives.
         (_,funOutIds) <- List.mapAccumLM (mkFunOut tcm) isCollected disJoint
         -- Create "substitutions" of the form [f X Y := f_out]
         let substitution = zip (map fst disJoint) (map Var funOutIds)
         -- For the actual case expression: substitute occurrences of the
         -- disjoint expressions (f X Y) by a variable reference to the lifted
         -- expression (f_out)
         let isCtx1 = extendInScopeSetList isCtx funOutIds
         (e1,_,collected1) <- collectGlobals isCtx1 substitution [] e
         -- For every to-lift expression create (the generalization of):
         --
         -- let f_tupIn = case x of {A -> (3,y); B -> (x,x)}
         --     f_arg0  = case f_tupIn of (l,_) -> l
         --     f_arg1  = case f_tupIn of (_,r) -> r
         -- in  f f_arg0 f_arg0
         --
         -- if an argument is non-representable, the case-expression is inlined,
         -- and no let-binding will be created for it.
         --
         -- NB: The case-trees must come from the substituted case-expression:
         -- substituting in their copies of its let-bindings separately could
         -- replace a different application of 'f' (#3613).
         --
         -- NB: mkDisJointGroup needs the context InScopeSet, isCtx1, to determine
         -- whether expressions reference variables from the context, or
         -- variables inside a let-expression inside one of the alternatives.
         lifted <- mapM (mkDisjointGroup isCtx1 . lookupCollected collected1 . fst)
                        disJoint
         -- Let-bind all the lifted function
         let lb = Let (Rec (zip funOutIds lifted)) e1
         -- Do an initial dead-code elimination pass, as `mkDisJoint` doesn't
         -- clean-up unused let-binders. A lifted expression only refers to its
         -- own `_out` binder in such an unused let-binder.
         lb1 <- bottomupR $(asRewriteQ deadCode) ctx lb
         -- The lifted expressions can depend on each other. For example, `f` and
         -- `g` in `case b of {True -> f (g x); False -> g (f y)}`. Leave one
         -- function of every such combinational loop in the alternatives.
         --
         -- TODO: This misses loops that also go through a recursive let-binding
         -- around the case-expression, such as `f` and `t` in
         -- `t = case b of {True -> (f x, y); False -> (y, f (fst t))}`.
         case loopBreakers lb1 of
           [] -> changed lb1
           breakers -> liftDisjoint tcm isCollected
             [d | (d,funOutId) <- zip disJoint funOutIds, funOutId `notElem` breakers]

    loopBreakers = \case
      Let (bindToList -> bs) _ ->
        [i | Graph.CyclicSCC ((i,_):_) <- sccLetBindings bs]
      _ -> []

    -- Functions and types that are bound inside the case-expression itself cannot
    -- be lifted out of it. Several alternatives can have calls of such a function,
    -- if they are copies of the same expression.
    canLift tcm (fun,tree) =
      isDisjoint tree &&
      all (`onlyMentions` isCtx)
          (Left fun : concatMap (map Right . Either.rights . snd) tree) &&
      not (selectsClockOrReset tcm (map snd (Foldable.toList tree)))

    -- A multiplexer in a clock or an asynchronous reset can cause glitches, so
    -- don't merge applications with different clocks or resets.
    selectsClockOrReset tcm applications = or
      [ containsClockOrReset tcm (inferCoreTypeOf tcm arg)
      | args@(Left arg:_) <- map (map (first stripTicks)) (List.transpose applications)
      , not (areShared tcm isCtx args)
      ]

    -- Make the let-binder for the lifted expressions
    mkFunOut tcm isN (fun,cs) = do
      let (_ticks,args) = Maybe.fromMaybe
                            (error ($curLoc ++ "mkFunOut: no disjoint groups"))
                            (Maybe.listToMaybe (Foldable.toList cs))
          ty  = inferCoreTypeOf tcm (mkApps fun args)
          nm  = decFunName fun
          nm1 = nm `Text.append` "_out"
      nm2 <- mkInternalVar isN nm1 ty
      return (extendInScopeSet isN nm2,nm2)

    -- Find the case-tree of a lifted function in the substituted
    -- case-expression. Substituting does not change which applications are
    -- collected, so there always is one.
    lookupCollected collected1 fun = case List.lookup fun collected1 of
      Just cs -> (fun, cs)
      Nothing -> error ($curLoc ++ "no case-tree for " ++ showPpr fun)

disjointExpressionConsolidationWorker _ e _ _ _ = return e

-- | Take groups of recursive let-bindings out of the alternatives of a
-- case-expression, if they don't mention variables that are bound there.
--
-- Doing the same for other let-bindings would hide the applications in them from
-- 'collectGlobals'. It doesn't look inside recursive groups to begin with.
floatRecursiveLets
  :: InScopeSet
  -- ^ All variables in the expression, both free and bound
  -> Term
  -> ([LetBinding], Term)
floatRecursiveLets is0 e0 = (floated, e1)
 where
  (e1, (_, floated)) = State.runState (go [] e0) (is0, [])

  -- The first argument is the list of variables bound by the expressions that we
  -- traversed
  go :: [Var Term] -> Term -> State (InScopeSet, [LetBinding]) Term
  go bound = \case
    Case scrut ty alts -> Case scrut ty <$> mapM (goAlt bound) alts
    Let (NonRec i e) body -> Let (NonRec i e) <$> go (i : bound) body
    Let (Rec binds) body -> goGroups bound (sccLetBindings binds) body
    Tick tick e -> Tick tick <$> go bound e
    e -> return e

  goAlt bound (pat, e) = (pat,) <$> go (coerce tvs ++ ids ++ bound) e
   where
    (tvs, ids) = patIds pat

  goGroups bound [] body = go bound body
  goGroups bound (Graph.CyclicSCC binds : groups) body
    | all (localVarsDoNotOccurIn bound . snd) binds = do
        (isN, floatedN) <- State.get
        let (isN1, binders) = List.mapAccumL uniqueBinder isN (map fst binds)
            subst = extendIdSubstList (mkSubst isN1)
                                      (zip (map fst binds) (map Var binders))
            substitute = substTm "floatRecursiveLets" subst
        State.put (isN1, zip binders (map (substitute . snd) binds) ++ floatedN)
        goGroups bound (map (fmap (second substitute)) groups) (substitute body)
  goGroups bound (group:groups) body = do
    let binds = Graph.flattenSCC group
    Let (mkBinds group) <$> goGroups (map fst binds ++ bound) groups body

  mkBinds (Graph.AcyclicSCC (i, e)) = NonRec i e
  mkBinds (Graph.CyclicSCC binds) = Rec binds

  uniqueBinder isN i = (extendInScopeSet isN i1, i1)
   where
    i1 = uniqAway isN i

decFunName :: Term -> OccName
decFunName fun = last . Text.splitOn "." $ case collectArgs fun of
  (Var v, _) -> nameOcc (varName v)
  (Prim p, _) -> primName p
  _ -> "complex_expression"

data CaseTree a
  = Leaf a
  | LB [LetBinding] (CaseTree a)
  | Branch Term [(Pat,CaseTree a)]
  deriving (Eq,Show,Functor,Foldable)

instance Applicative CaseTree where
  pure = Leaf
  liftA2 f (Leaf a) (Leaf b) = Leaf (f a b)
  liftA2 f (LB lb c1) (LB _ c2) = LB lb (liftA2 f c1 c2)
  liftA2 f (Branch scrut alts1) (Branch _ alts2) =
    Branch scrut (zipWith (\(p1,a1) (_,a2) -> (p1,liftA2 f a1 a2)) alts1 alts2)
  liftA2 _ _ _ = error "CaseTree.liftA2: internal error, this should not happen."

-- | Ticks and arguments of an application collected from an expression
type AppliedTo = ([TickInfo], [Either Term Type])

-- | Test if a 'CaseTree' collected from an expression indicates that
-- application of a global binder is disjoint: occur in separate branches of a
-- case-expression.
isDisjoint :: CaseTree AppliedTo
           -> Bool
isDisjoint (Branch _ [_]) = False
isDisjoint ct = go ct
  where
    go (Leaf _)             = False
    go (LB _ ct')           = go ct'
    go (Branch _ [])        = False
    go (Branch _ [(_,x)])   = go x
    go b@(Branch _ (_:_:_)) =
      allEqual (map (Either.rights . snd) (Foldable.toList b))

-- | Test if all elements in a list are equal to each other.
allEqual :: Eq a => [a] -> Bool
allEqual []     = True
allEqual (x:xs) = all (== x) xs

-- | Collect 'CaseTree's for (potentially) disjoint applications of globals out
-- of an expression. Also substitute truly disjoint applications of globals by a
-- reference to a lifted out application.
collectGlobals
  :: InScopeSet
  -> [(Term,Term)]
  -- ^ Substitution of (applications of) a global binder by a reference to a
  -- lifted term.
  -> [Term]
  -- ^ List of already seen global binders
  -> Term
  -- ^ The expression
  -> NormalizeSession (Term, InScopeSet, [(Term, CaseTree AppliedTo)])
collectGlobals is0 substitution seen (Case scrut ty alts) = do
  rec (alts1, isAlts, collectedAlts) <-
        collectGlobalsAlts is0 substitution seen scrut1 alts
      (scrut1, isScrut, collectedScrut) <-
        collectGlobals is0 substitution (map fst collectedAlts ++ seen) scrut
  return ( Case scrut1 ty alts1
         , unionInScope isAlts isScrut
         , collectedAlts ++ collectedScrut )

collectGlobals is0 substitution seen e@(collectArgsTicks -> (fun, args@(_:_), ticks))
  | not (isConstant e) = do
    tcm <- Lens.view tcCache
    bndrs <- Lens.use bindings
    evaluate <- Lens.view evaluator
    ids <- Lens.use uniqSupply
    let (ids1,ids2) = splitSupply ids
    uniqSupply Lens..= ids2
    gh <- Lens.use globalHeap
    let eval = (Lens.view Lens._3) . whnf' evaluate bndrs mempty tcm gh ids1 is0 False
    let eTy  = inferCoreTypeOf tcm e
    untran <- isUntranslatableType False eTy
    case untran of
      -- Don't lift out non-representable values, because they cannot be let-bound
      -- in our desired normal form.
      False -> do
        -- Look for, and substitute by, disjoint applications of globals in
        -- the arguments first before considering the current term in function
        -- position. Doing it in the other order (this term in function position
        -- first, followed by arguments) resulted in issue #1322
        (args1,isArgs,collectedArgs) <-
          collectGlobalsArgs is0 substitution seen args
        let seenInArgs = map fst collectedArgs ++ seen
            isInteresting = interestingToLift is0 eval fun args ticks
        case isInteresting of
          Just fun1 | fun1 `notElem` seenInArgs -> do
            let e1 = Maybe.fromMaybe (mkApps (mkTicks fun1 ticks) args1) (List.lookup fun1 substitution)
            return (e1,isArgs,(fun1,Leaf (ticks,args1)):collectedArgs)
          _ -> return (mkApps (mkTicks fun ticks) args1, isArgs, collectedArgs)
      _ -> return (e,is0,[])

-- FIXME: This duplicates A LOT of let-bindings, where I just pray that after
-- the ANF, CSE, and DeadCodeRemoval pass all duplicates are removed.
--
-- I think we should be able to do better, but perhaps we cannot fix it here.
collectGlobals is0 substitution seen (Let (bindView -> (lbs, mkBind)) body) = do
  let is1 = extendInScopeSetList is0 (map fst lbs)
  (body1,isBody,collectedBody) <-
    collectGlobals is1 substitution seen body
  (lbs1,isBndrs,collectedBndrs) <-
    collectGlobalsLbs is1 substitution (map fst collectedBody ++ seen) lbs
  return ( Let (mkBind lbs1) body1
         , unionInScope isBody isBndrs
         , map (second (LB lbs1)) (collectedBody ++ collectedBndrs)
         )

collectGlobals is0 substitution seen (Tick t e) = do
  (e1,is1,collected) <- collectGlobals is0 substitution seen e
  return (Tick t e1, is1, collected)

collectGlobals is0 _ _ e = return (e,is0,[])

-- | Collect 'CaseTree's for (potentially) disjoint applications of globals out
-- of a list of application arguments. Also substitute truly disjoint
-- applications of globals by a reference to a lifted out application.
collectGlobalsArgs
  :: InScopeSet
  -> [(Term,Term)] -- ^ Substitution of (applications of) a global
                   -- binder by a reference to a lifted term.
  -> [Term] -- ^ List of already seen global binders
  -> [Either Term Type] -- ^ The list of arguments
  -> NormalizeSession
       ( [Either Term Type]
       , InScopeSet
       , [(Term, CaseTree AppliedTo)]
       )
collectGlobalsArgs is0 substitution seen args = do
    ((is1,_),(args',collected)) <- second unzip <$> List.mapAccumLM go (is0,seen) args
    return (args',is1,concat collected)
  where
    go (isN0,s) (Left tm) = do
      (tm',isN1,collected) <- collectGlobals isN0 substitution s tm
      return ((isN1,map fst collected ++ s),(Left tm',collected))
    go (isN,s) (Right ty) = return ((isN,s),(Right ty,[]))

-- | Collect 'CaseTree's for (potentially) disjoint applications of globals out
-- of a list of alternatives. Also substitute truly disjoint applications of
-- globals by a reference to a lifted out application.
collectGlobalsAlts ::
     InScopeSet
  -> [(Term,Term)] -- ^ Substitution of (applications of) a global
                   -- binder by a reference to a lifted term.
  -> [Term] -- ^ List of already seen global binders
  -> Term -- ^ The subject term
  -> [Alt] -- ^ The list of alternatives
  -> NormalizeSession
       ( [Alt]
       , InScopeSet
       , [(Term, CaseTree AppliedTo)]
       )
collectGlobalsAlts is0 substitution seen scrut alts = do
    (is1,(alts',collected)) <- second unzip <$> List.mapAccumLM go is0 alts
    let collectedM  = map (Map.fromList . map (second (:[]))) collected
        collectedUN = Map.unionsWith (++) collectedM
        collected'  = map (second (Branch scrut)) (Map.toList collectedUN)
    return (alts',is1,collected')
  where
    go isN0 (p,e) = do
      let isN1 = extendInScopeSetList isN0 (snd (patIds p))
      (e',isN2,collected) <- collectGlobals isN1 substitution seen e
      return (isN2,((p,e'),map (second (p,)) collected))

-- | Collect 'CaseTree's for (potentially) disjoint applications of globals out
-- of a list of let-bindings. Also substitute truly disjoint applications of
-- globals by a reference to a lifted out application.
collectGlobalsLbs ::
     InScopeSet
  -> [(Term,Term)] -- ^ Substitution of (applications of) a global
                   -- binder by a reference to a lifted term.
  -> [Term] -- ^ List of already seen global binders
  -> [LetBinding] -- ^ The list let-bindings
  -> NormalizeSession
       ( [LetBinding]
       , InScopeSet
       , [(Term, CaseTree AppliedTo)]
       )
collectGlobalsLbs is0 substitution seen lbs = do
    let lbsSCCs = sccLetBindings lbs
    ((is1,_),(lbsSCCs1,collected)) <-
      second unzip <$> List.mapAccumLM go (is0,seen) lbsSCCs
    return (Graph.flattenSCCs lbsSCCs1,is1,concat collected)
  where
    go :: (InScopeSet,[Term]) -> Graph.SCC LetBinding
       -> NormalizeSession
            ( (InScopeSet, [Term])
            , ( Graph.SCC LetBinding
              , [(Term, CaseTree AppliedTo)]
              )
            )
    go (isN0,s) (Graph.AcyclicSCC (id_, e)) = do
      (e',isN1,collected) <- collectGlobals isN0 substitution s e
      return ((isN1,map fst collected ++ s),(Graph.AcyclicSCC (id_,e'),collected))
    -- TODO: This completely skips recursive let-bindings in the collection of
    -- potentially disjoint applications of globals; and skips substituting truly
    -- disjoint applications of globals by a reference to a lifted out application.
    --
    -- This is to prevent the creation of combinational loops that have occurred
    -- "in the wild", but for which we have not been able to a create small
    -- unit test that triggers this creation-of-combinational-loops bug.
    -- Completely skipping recursive let-bindings is taking the hammer to
    -- solving this bug, without knowing whether a scalpel even existed and what
    -- it might look like. We should at some point think hard how traversing
    -- recursive let-bindings can introduce combinational loops, and whether
    -- there exists a solution that can traverse recursive let-bindings,
    -- finding more opportunities for DEC, while not introducing combinational
    -- loops.
    go acc scc@(Graph.CyclicSCC {}) = return (acc,(scc,[]))

-- | Given a case-tree corresponding to a disjoint interesting \"term-in-a-
-- function-position\", return a let-expression: where the let-binding holds
-- a case-expression selecting between the distinct arguments of the case-tree,
-- and the body is an application of the term applied to the shared arguments of
-- the case tree, and variable references to the created let-bindings.
--
-- case-expressions whose type would be non-representable are not let-bound,
-- but occur directly in the argument position of the application in the body
-- of the let-expression.
mkDisjointGroup
  :: InScopeSet
  -- ^ Variables in scope at the very top of the case-tree, i.e., the original
  -- expression
  -> (Term,CaseTree AppliedTo)
  -- ^ Case-tree of arguments belonging to the applied term.
  -> NormalizeSession Term
mkDisjointGroup inScope (fun,cs) = do
    tcm <- Lens.view tcCache
    let funName = decFunName fun
        (ticks,args) = unzip (Foldable.toList cs)
        argLen = case args of
                   [] -> error "mkDisjointGroup: no disjoint groups"
                   l:_ -> length l
        -- Keep the ticks, e.g. names given by the user, that all applications share
        sharedTicks = foldr1 List.intersect ticks
        csT :: [CaseTree (Either Term Type)] -- "Transposed" 'CaseTree [Either Term Type]'
        csT = map (\i -> fmap ((!!i) . snd) cs) [0..(argLen-1)] -- sequenceA does the wrong thing
    (lbs,newArgs) <- List.mapAccumRM (\lbs (c,pos) -> do
      let cL = Foldable.toList c
      case (cL, areShared tcm inScope (fmap (first stripTicks) cL)) of
        (Right ty:_, True) ->
          return (lbs,Right ty)
        (Right _:_, False) ->
          error ("mkDisjointGroup: non-equal type arguments: " <>
                 showPpr (Either.rights cL))
        (Left tm:_, True) ->
          return (lbs,Left tm)
        (Left tm:_, False) -> do
          let ty = inferCoreTypeOf tcm tm
          let err = error ("mkDisjointGroup: mixed type and term arguments: " <> show cL)
          (lbM,arg) <- disJointSelProj inScope ty (Either.fromLeft err <$> c) funName pos
          case lbM of
            Just lb -> return (lb:lbs, Left arg)
            _ -> return (lbs, Left arg)
        ([], _) ->
          error "mkDisjointGroup: no arguments"
      ) [] (zip csT [0..])
    let funApp = mkApps (mkTicks fun sharedTicks) newArgs
    tupTcm <- Lens.view tupleTcCache
    case lbs of
      [] ->
        return funApp
      [(v,(ty,ct))] -> do
        let e = genCase tcm tupTcm ty [ty] (fmap (:[]) ct)
        return (Let (Rec [(v,e)]) funApp)
      _ -> do
        let (vs,zs) = unzip lbs
            csL :: [CaseTree Term]
            (tys,csL) = unzip zs
            csLT :: CaseTree [Term]
            csLT = fmap ($ []) (foldr1 (liftA2 (.)) (fmap (fmap (:)) csL))
            bigTupTy = mkBigTupTy tcm tupTcm tys
            ct = genCase tcm tupTcm bigTupTy tys csLT
        tupIn <- mkInternalVar inScope (funName <> "_tupIn") bigTupTy
        projections <-
          Monad.zipWithM (\v n ->
            (v,) <$> mkBigTupSelector inScope tcm tupTcm (Var tupIn) tys n)
            vs [0..]
        return (Let (Rec ((tupIn,ct):projections)) funApp)

-- | Create a selector for the case-tree of the argument. If the argument is
-- representable create a let-binding for the created selector, and return
-- a variable reference to this let-binding. If the argument is not representable
-- return the selector directly.
disJointSelProj
  :: InScopeSet
  -> Type
  -- ^ Types of the argument
  -> CaseTree Term
  -- ^ The case-tree of argument
  -> OccName
  -- ^ Name of the lifted function
  -> Word
  -- ^ Position of the argument
  -> NormalizeSession (Maybe (Id, (Type, CaseTree Term)),Term)
disJointSelProj inScope argTy cs funName argN = do
    tcm <- Lens.view tcCache
    tupTcm <- Lens.view tupleTcCache
    let sel = genCase tcm tupTcm argTy [argTy] (fmap (:[]) cs)
    untran <- isUntranslatableType False argTy
    case untran of
      True -> return (Nothing, sel)
      False -> do
        argId <- mkInternalVar inScope (funName <> "_arg" <> showt argN) argTy
        return (Just (argId,(argTy,cs)), Var argId)

-- | Arguments are shared between invocations if:
--
-- * They contain _no_ references to locally-bound variables
-- * Are either:
--     1. All equal
--     2. A proof of an equality: we don't care about the shape of a proof.
--
--        Whether we have `Refl : True ~ True` or `SomeAxiom : (1 <=? 2) ~ True`
--        it doesn't matter, since when we normalize both sides we always end
--        up with a proof of `True ~ True`.
--        Since DEC only fires for applications where all the type arguments
--        are equal, we can deduce that all equality arguments witness the same
--        equality, hence we don't have to care about the shape of the proof.
areShared :: TyConMap -> InScopeSet -> [Either Term Type] -> Bool
areShared _   _       []       = True
areShared tcm inScope xs@(x:_) =
  x `onlyMentions` inScope && (isProof x || allEqual xs)
 where
  isProof (Left co) = case tyView (inferCoreTypeOf tcm co) of
    TyConApp (nameOcc -> nm) _ ->  nm == fromTHName ''(~)
    _ -> False
  isProof _ = False

-- | Test if all free local variables of a term or type are in scope
onlyMentions :: Either Term Type -> InScopeSet -> Bool
onlyMentions x inScope = case x of
  Right ty -> getAll (Lens.foldMapOf (typeFreeVars' isLocallyBound mempty)
                                     (const (All False)) ty)
  Left tm  -> getAll (Lens.foldMapOf (termFreeVars' isLocallyBound)
                                     (const (All False)) tm)
 where
  isLocallyBound :: Var a -> Bool
  isLocallyBound v = not (isGlobalId v) && v `notElemInScopeSet` inScope

-- | Create a case-expression that selects between the distinct arguments given
-- a case-tree
genCase :: TyConMap
        -> IntMap TyConName
        -> Type -- ^ Type of the alternatives
        -> [Type] -- ^ Types of the arguments
        -> CaseTree [Term] -- ^ CaseTree of arguments
        -> Term
genCase tcm tupTcm ty argTys = go
  where
    go (Leaf tms) =
      mkBigTupTm tcm tupTcm (List.zipEqual argTys tms)

    go (LB lb ct) =
      Let (Rec lb) (go ct)

    go (Branch scrut [(p,ct)]) =
      let ct' = go ct
          (ptvs,pids) = patIds p
      in  if (coerce ptvs ++ coerce pids) `localVarsDoNotOccurIn` ct'
             then ct'
             else Case scrut ty (addDefault scrut [(p,ct')])

    go (Branch scrut pats) =
      Case scrut ty (addDefault scrut (map (second go) pats))

    -- A 'CaseTree' only contains alternatives for the branches in which the
    -- lifted function is applied, so the case-expressions generated from it
    -- are not necessarily exhaustive (#2770). e.g. for
    --
    -- @
    -- case x of
    --   Left y  -> f y
    --   Right z -> case z of
    --     Left a  -> h a
    --     Right w -> f w
    -- @
    --
    -- the transformation will (naively) rewrite it to:
    --
    -- @
    -- case x of
    --   Left y  -> f_shared
    --   Right z -> case z of
    --     Left a  -> h a
    --     Right w -> f_shared
    --  where
    --   f_shared = f f_arg
    --   f_arg = case x of
    --     Left y -> y
    --     Right z -> case z of
    --       Right w -> w
    -- @
    --
    -- Note that the case on @z@ doesn't have a 'Left' branch. It doesn't need
    -- to, because it only gets called in cases where it has already been proven
    -- that z ~ Right. Still, this is malformed Core and the evaluator will
    -- crash on it if it ever sees it. We therefore add a 'DefaultPat'.
    --
    -- XXX: For GADT-like constructors (e.g. Vec) counting alternatives cannot
    --      tell whether missing constructors can match. We therefore leave those
    --      alone. Handle smarter in the future?
    addDefault :: Term -> [(Pat,Term)] -> [(Pat,Term)]
    addDefault scrut alts
      | any (isDefaultPat . fst) alts
      = alts
      -- Literal patterns can never cover all values
      | any (isLitPat . fst) alts
      = defaultAlt : alts
      | TyConApp tcNm _ <- tyView (coreView tcm (inferCoreTypeOf tcm scrut))
      , Just tc <- UniqMap.lookup tcNm tcm
      , let dcs = tyConDataCons tc
      , all isVanillaDc dcs
      , length dcs > length alts
      = -- In Core, default patterns always come first
        defaultAlt : alts
      | otherwise
      = alts

    defaultAlt = (DefaultPat, TyApp (Prim NP.undefined) ty)

    isDefaultPat DefaultPat = True
    isDefaultPat _ = False

    isLitPat LitPat{} = True
    isLitPat _ = False

    isVanillaDc dc =
      null (dcExtTyVars dc) &&
      all (Maybe.isNothing . typeEq tcm) (dcArgTys dc)

-- | Lookup the TyConName and DataCon for a tuple of size n
findTup :: TyConMap -> IntMap TyConName -> Int -> (TyConName,DataCon)
findTup tcm tupTcm n =
  Maybe.fromMaybe (error ("Cannot build " <> show n <> "-tuble")) $ do
    tupTcNm <- IntMap.lookup n tupTcm
    tupTc <- UniqMap.lookup tupTcNm tcm
    tupDc <- Maybe.listToMaybe (tyConDataCons tupTc)
    return (tupTcNm,tupDc)

mkBigTupTm :: TyConMap -> IntMap TyConName -> [(Type,Term)] -> Term
mkBigTupTm tcm tupTcm args = snd $ mkBigTup tcm tupTcm args

mkSmallTup,mkBigTup :: TyConMap -> IntMap TyConName -> [(Type,Term)] -> (Type,Term)
mkSmallTup _ _ [] = error $ $curLoc ++ "mkSmallTup: Can't create 0-tuple"
mkSmallTup _ _ [(ty,tm)] = (ty,tm)
mkSmallTup tcm tupTcm args = (ty,tm)
  where
    (argTys,tms) = unzip args
    (tupTcNm,tupDc) = findTup tcm tupTcm (length args)
    tm = mkApps (Data tupDc) (map Right argTys ++ map Left tms)
    ty = mkTyConApp tupTcNm argTys

mkBigTup tcm tupTcm = mkChunkified (mkSmallTup tcm tupTcm)

mkSmallTupTy,mkBigTupTy
  :: TyConMap
  -> IntMap TyConName
  -> [Type]
  -> Type
mkSmallTupTy _ _ [] = error $ $curLoc ++ "mkSmallTupTy: Can't create 0-tuple"
mkSmallTupTy _ _ [ty] = ty
mkSmallTupTy tcm tupTcm tys = mkTyConApp tupTcNm tys
  where
    m = length tys
    (tupTcNm,_) = findTup tcm tupTcm m

mkBigTupTy tcm tupTcm = mkChunkified (mkSmallTupTy tcm tupTcm)

mkSmallTupSelector,mkBigTupSelector
  :: MonadUnique m
  => InScopeSet
  -> TyConMap
  -> IntMap TyConName
  -> Term
  -> [Type]
  -> Int
  -> m Term
mkSmallTupSelector _ _ _ scrut [_] 0 = return scrut
mkSmallTupSelector _ _ _ _     [_] n = error $ $curLoc ++ "mkSmallTupSelector called with one type, but to select " ++ show n
mkSmallTupSelector inScope tcm _ scrut _ n = mkSelectorCase ($curLoc ++ "mkSmallTupSelector") inScope tcm scrut 1 n

mkBigTupSelector inScope tcm tupTcm scrut tys n = go (chunkify tys)
  where
    go [_] = mkSmallTupSelector inScope tcm tupTcm scrut tys n
    go tyss = do
      let (nOuter,nInner) = divMod n mAX_TUPLE_SIZE
          tyss' = map (mkSmallTupTy tcm tupTcm) tyss
      outer <- mkSmallTupSelector inScope tcm tupTcm scrut tyss' nOuter
      inner <- mkSmallTupSelector inScope tcm tupTcm outer (tyss List.!! nOuter) nInner
      return inner


-- | Determine if a term in a function position is interesting to lift out of
-- of a case-expression.
--
-- This holds for all global functions, and certain primitives. Currently those
-- primitives are:
--
-- * All non-cheap multiplications
-- * All division-like operations with a non-cheap divisor
--
-- Multiplying/dividing by zero or powers of two are considered cheap and
-- isn't lifted out.
interestingToLift
  :: InScopeSet
  -- ^ in scope
  -> (Term -> Term)
  -- ^ Evaluator
  -> Term
  -- ^ Term in function position
  -> [Either Term Type]
  -- ^ Arguments
  -> [TickInfo]
  -- ^ Tick annoations
  -> Maybe Term
interestingToLift inScope _ e@(Var v) _ ticks =
  if NoDeDup `notElem` ticks && (isGlobalId v ||  v `elemInScopeSet` inScope)
     then (Just e)
     else Nothing
interestingToLift inScope eval e@(Prim pInfo) args ticks
  | NoDeDup `notElem` ticks = do
  let notCheap
        | primName pInfo `HashSet.member` multiplications = bothNotPow2
        | primName pInfo `HashSet.member` divisions = lastNotPow2
        | otherwise = False
  if notCheap || DeDup `elem` ticks then
    Just e
  else if isHOTy (coreTypeOf pInfo) then do
    let anyInteresting = List.any (Maybe.isJust . isInteresting) lArgs
    if anyInteresting then Just e else Nothing
  else
    Nothing

  where
    isInteresting = (\(x, y, z) -> interestingToLift inScope eval x y z) . collectArgsTicks
    lArgs       = Either.lefts args

    lastNotPow2 = case lArgs of
                    [] -> True
                    _  -> not (termIsPow2 (last lArgs))
    -- | This only looks at the last two arguments, skipping over any constraints if they exist
    bothNotPow2 = go lArgs
     where
      go xs = case xs of
                [] -> True
                [a] -> not (termIsPow2 a)
                [a,b] -> not (termIsPow2 a) && not (termIsPow2 b)
                (_:rest) -> go rest

    termIsPow2 e' = case eval e' of
      Literal l -> literalIsPow2 l
      a -> case collectArgs a of
        -- E.g. `I# 2#`
        (Data _,[Left (Literal l)]) -> literalIsPow2 l
        (Prim p,[Right _,Left _,       Left (Literal (IntegerLiteral n))])
          | isFromInt (primName p) -> isPow2 n
        (Prim p,[Right _,Left _,Left _,Left (Literal (IntegerLiteral n))])
          | primName p == fromTHName 'Clash.Sized.Internal.BitVector.fromInteger#  -> isPow2 n
        _ -> False

    literalIsPow2 l = case l of
      IntegerLiteral n -> isPow2 n
      NaturalLiteral n -> isPow2 n
      IntLiteral n -> isPow2 n
      Int8Literal n -> isPow2 n
      Int16Literal n -> isPow2 n
      Int32Literal n -> isPow2 n
      Int64Literal n -> isPow2 n
      WordLiteral n -> isPow2 n
      Word8Literal n -> isPow2 n
      Word16Literal n -> isPow2 n
      Word32Literal n -> isPow2 n
      Word64Literal n -> isPow2 n
      _ -> False

    -- This used to contain (x /= 0), but multiplying by zero is free
    isPow2 x = (x .&. (complement x + 1)) == x

    isHOTy t = case splitFunForallTy t of
      (args',_) -> any isPolyFunTy (Either.rights args')

interestingToLift _ _ _ _ _ = Nothing

-- | Multiplications that 'interestingToLift' lifts out
multiplications :: HashSet Text.Text
multiplications = HashSet.fromList $ map fromTHName
  [ '(Clash.Sized.Internal.BitVector.*#)
  , 'Clash.Sized.Internal.BitVector.times#
  , '(Clash.Sized.Internal.Index.*#)
  , 'Clash.Sized.Internal.Index.times#
  , '(Clash.Sized.Internal.Signed.*#)
  , 'Clash.Sized.Internal.Signed.times#
  , '(Clash.Sized.Internal.Unsigned.*#)
  , 'Clash.Sized.Internal.Unsigned.times#
  , 'GHC.Num.Integer.integerMul
  , 'GHC.Num.Natural.naturalMul
  , '(GHC.Prim.*#)
  , 'GHC.Prim.timesInt8#
  , 'GHC.Prim.timesInt16#
  , 'GHC.Prim.timesInt32#
  , 'GHC.Prim.timesInt64#
  , 'GHC.Prim.timesWord#
  , 'GHC.Prim.timesWord8#
  , 'GHC.Prim.timesWord16#
  , 'GHC.Prim.timesWord32#
  , 'GHC.Prim.timesWord64#
  ]

-- | Division-like operations that 'interestingToLift' lifts out
divisions :: HashSet Text.Text
divisions = HashSet.fromList $ map fromTHName
  [ 'Clash.Sized.Internal.BitVector.quot#
  , 'Clash.Sized.Internal.BitVector.rem#
  , 'Clash.Sized.Internal.Index.quot#
  , 'Clash.Sized.Internal.Index.rem#
  , 'Clash.Sized.Internal.Signed.rem#
  , 'Clash.Sized.Internal.Signed.quot#
  , 'Clash.Sized.Internal.Signed.div#
  , 'Clash.Sized.Internal.Signed.mod#
  , 'Clash.Sized.Internal.Unsigned.quot#
  , 'Clash.Sized.Internal.Unsigned.rem#
  , 'GHC.Base.quotInt
  , 'GHC.Base.remInt
  , 'GHC.Base.divInt
  , 'GHC.Base.modInt
  , 'GHC.Classes.divInt#
  , 'GHC.Classes.modInt#
  , 'GHC.Num.Integer.integerDiv
  , 'GHC.Num.Integer.integerMod
  , 'GHC.Num.Integer.integerQuot
  , 'GHC.Num.Integer.integerRem
  , 'GHC.Num.Integer.integerDivMod#
  , 'GHC.Num.Integer.integerQuotRem#
  , 'GHC.Num.Natural.naturalQuot
  , 'GHC.Num.Natural.naturalRem
  , 'GHC.Prim.quotInt#
  , 'GHC.Prim.remInt#
  , 'GHC.Prim.quotRemInt#
  , 'GHC.Prim.quotInt8#
  , 'GHC.Prim.remInt8#
  , 'GHC.Prim.quotRemInt8#
  , 'GHC.Prim.quotInt16#
  , 'GHC.Prim.remInt16#
  , 'GHC.Prim.quotRemInt16#
  , 'GHC.Prim.quotInt32#
  , 'GHC.Prim.remInt32#
  , 'GHC.Prim.quotRemInt32#
  , 'GHC.Prim.quotInt64#
  , 'GHC.Prim.remInt64#
  , 'GHC.Prim.quotWord#
  , 'GHC.Prim.remWord#
  , 'GHC.Prim.quotRemWord#
  , 'GHC.Prim.quotWord8#
  , 'GHC.Prim.remWord8#
  , 'GHC.Prim.quotRemWord8#
  , 'GHC.Prim.quotWord16#
  , 'GHC.Prim.remWord16#
  , 'GHC.Prim.quotRemWord16#
  , 'GHC.Prim.quotWord32#
  , 'GHC.Prim.remWord32#
  , 'GHC.Prim.quotRemWord32#
  , 'GHC.Prim.quotWord64#
  , 'GHC.Prim.remWord64#
  ]

fromTHName :: TH.Name -> Text.Text
fromTHName = Text.pack . show
