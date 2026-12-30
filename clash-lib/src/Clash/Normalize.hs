{-|
  Copyright   :  (C) 2012-2016, University of Twente,
                     2016     , Myrtle Software Ltd,
                     2017     , Google Inc.,
                     2021-2026, QBayLogic B.V.
  License     :  BSD2 (see the file LICENSE)
  Maintainer  :  QBayLogic B.V. <devops@qbaylogic.com>

  Turn CoreHW terms into normalized CoreHW Terms
-}

{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE QuasiQuotes #-}
{-# LANGUAGE TemplateHaskell #-}

--{-# OPTIONS_GHC -ddump-splices #-}

module Clash.Normalize where

import           Control.Exception                (throw)
import qualified Control.Lens                     as Lens
import           Control.Monad                    ((>=>), forM_, when)
import           Control.Monad.IO.Class           (liftIO)
import           Control.Monad.State.Strict       (State)
import           Data.Default                     (def)
import           Data.Either                      (lefts,partitionEithers,rights)
import           Data.Graph                       (SCC (..), stronglyConnComp)
import qualified Data.IntMap                      as IntMap
import qualified Data.IORef                       as IORef
import           Clash.Data.UniqMap               (UniqMap)
import qualified Clash.Data.UniqMap               as UniqMap
import           Data.List
  (intercalate, intersect, mapAccumL)
import qualified Data.List                        as List
import qualified Data.HashMap.Strict              as HashMap
import qualified Data.Map                         as Map
import qualified Data.Maybe                       as Maybe
import qualified Data.Set                         as Set
import qualified Data.Set.Lens                    as Lens

#if MIN_VERSION_prettyprinter(1,7,0)
import           Prettyprinter                    (vcat)
#else
import           Data.Text.Prettyprint.Doc        (vcat)
#endif

import           GHC.BasicTypes.Extra             (isNoInline)
import           GHC.Types.SrcLoc                 (isGoodSrcSpan)

import           Clash.Annotations.BitRepresentation.Internal
  (CustomReprs)
import           Clash.Core.Evaluator.Types as WHNF (Evaluator)
import           Clash.Core.FreeVars
  (freeLocalIds, globalIds)
import           Clash.Core.HasFreeVars           (notElemFreeVars)
import           Clash.Core.HasType
import           Clash.Core.PartialEval as PE     (Evaluator)
import           Clash.Core.Pretty                (PrettyOptions(..), showPpr, showPpr', ppr)
import           Clash.Core.Subst
  (extendGblSubstList, mkSubst, substTm)
import           Clash.Core.Name                  (Name (..), NameSort (..))
import           Clash.Core.Term
  (Term (..), collectArgs, collectArgsTicks, collectBndrs, mkApps, mkTicks,
   walkTerm)
import           Clash.Core.Type                  (Type, splitCoreFunForallTy)
import           Clash.Core.Util                  (renameIds)
import           Clash.Core.TyCon (TyConMap)
import           Clash.Core.Type                  (isFunTy, isPolyTy)
import           Clash.Core.Var                   (Id, Var (..), isLocalId)
import           Clash.Core.VarEnv
  (VarEnv, elemVarEnv, elemVarSet, eltsVarEnv, emptyInScopeSet, emptyVarEnv,
   extendVarEnv, lookupVarEnv, mapVarEnv,
   mkVarEnv, mkVarSet, notElemVarEnv, notElemVarSet, nullVarEnv, unionVarEnv)
import           Clash.Debug                      (traceIf)
import           Clash.Driver.Types
  (BindingMap, Binding(..), DebugOpts(..), ClashEnv(..))
import           Clash.Netlist.Types
  (HWMap, FilteredHWType(..))
import           Clash.Netlist.Util
  (splitNormalized)
import           Clash.Normalize.Strategy         (constantPropagation, normalization)
import           Clash.Normalize.Strategy.Spec    (flattenSpec)
import           Clash.Normalize.Types
import           Clash.Normalize.Util
import           Clash.Rewrite.StrategyDSL.TH     (compileStrategy)
import           Clash.Rewrite.Types
  (RewriteEnv (..), RewriteState (..), bindings, debugOpts, extra,
   tcCache, topEntities, newInlineStrategy)
import           Clash.Rewrite.Util
  (isUntranslatableType, runRewriteSession)
import           Clash.Util
import           Clash.Util.Interpolate           (i)
import           Clash.Util.Supply                (Supply)

import           Data.Binary                      (encode)
import qualified Data.ByteString                  as BS
import qualified Data.ByteString.Lazy             as BL

import           Clash.Rewrite.Types (RewriteStep(..))


-- | Run a NormalizeSession in a given environment
runNormalization
  :: ClashEnv
  -> Supply
  -- ^ UniqueSupply
  -> BindingMap
  -- ^ Global Binders
  -> (CustomReprs -> TyConMap -> Type ->
      State HWMap (Maybe (Either String FilteredHWType)))
  -- ^ Hardcoded Type -> HWType translator
  -> PE.Evaluator
  -- ^ Hardcoded evaluator for partial evaluation
  -> WHNF.Evaluator
  -- ^ Hardcoded evaluator for WHNF (old evaluator)
  -> VarEnv Bool
  -- ^ Map telling whether a components is part of a recursive group
  -> [Id]
  -- ^ topEntities
  -> NormalizeSession a
  -- ^ NormalizeSession to run
  -> IO a
runNormalization env supply globals typeTrans peEval eval rcsMap topEnts =
  runRewriteSession rwEnv rwState
  where
    -- TODO The RewriteEnv should just take ClashOpts.
    rwEnv     = RewriteEnv
                  env
                  typeTrans
                  peEval
                  eval
                  (mkVarSet topEnts)

    rwState   = RewriteState
                  0
                  mempty       -- transformAppliedCounters Map
                  mempty       -- transformTriedCounters Map
                  globals
                  supply
                  (error $ $(curLoc) ++ "Report as bug: no curFun",noSrcSpan)
                  0
                  (IntMap.empty, 0)
                  emptyVarEnv
                  Map.empty    -- hwTypeCache
                  normState

    normState = NormalizeState
                  emptyVarEnv
                  Map.empty
                  emptyVarEnv
                  emptyVarEnv
                  Map.empty
                  rcsMap
                  normalization
                  constantPropagation
                  HashMap.empty -- workFreeAppCache

normalize
  :: [Id]
  -> NormalizeSession BindingMap
normalize = go >=> unionWithCache
 where
  go []  = return emptyVarEnv
  go top = do
    (new,topNormalized) <- unzip <$> mapM normalize' top
    newNormalized <- normalize (concat new)
    return (unionVarEnv (mkVarEnv topNormalized) newNormalized)

  unionWithCache :: BindingMap -> NormalizeSession BindingMap
  unionWithCache env = do
    cache <- Lens.use (extra.normalized)
    -- We need to include the cache in our final result, forgetting to do so
    -- leads to https://github.com/clash-lang/clash-compiler/issues/3109
    --
    -- On the other hand, just returning the cache as our final result could
    -- not be enough, because normalize' might return a non-normalized binder
    -- that is later picked up and cleaned up by flattenCallTree.
    return (unionVarEnv cache env)

normalize' :: Id -> NormalizeSession ([Id], (Id, Binding Term))
normalize' nm = do
  exprM <- lookupVarEnv nm <$> Lens.use bindings
  let nmS = showPpr (varName nm)
  case exprM of
    Just (Binding nm' sp inl pr tm r) -> do
      tcm <- Lens.view tcCache
      topEnts <- Lens.view topEntities
      let isTop = nm `elemVarSet` topEnts
          ty0 = coreTypeOf nm'
          ty1 = if isTop then tvSubstWithTyEq ty0 else ty0

      -- check for polymorphic types
      when (isPolyTy ty1) $
        let msg = $curLoc ++ [i|
              Clash can only normalize monomorphic functions, but this is polymorphic:
              #{showPpr' def{displayUniques=False\} nm'}
              |]
            msgExtra | ty0 == ty1 = Nothing
                     | otherwise = Just $ [i|
              Even after applying type equality constraints it remained polymorphic:
              #{showPpr' def{displayUniques=False\} nm'{varType=ty1\}}
                         |]
        in throw (ClashException sp msg msgExtra)

      let (args,resTy) = splitCoreFunForallTy tcm ty1
          isTopEnt = nm `elemVarSet` topEnts
          isFunction = not $ null $ rights args

      -- check for function arguments of top entities
      when isTopEnt $ forM_ (rights args) $ \argTy ->
        when (isFunTy tcm argTy) $
          let msg = $curLoc ++ [i|
                Clash cannot translate function arguments of top entities, but
                this top entity has an argument of type:

                  #{showPpr' def{displayUniques=False\} argTy}

                Top entity:

                  #{showPpr' def{displayUniques=False\} nm'}
                |]
          in throw (ClashException sp msg Nothing)

      -- check for unrepresentable result type
      resTyRep <- not <$> isUntranslatableType False resTy
      if resTyRep
         then do
            tmNorm <- normalizeTopLvlBndr isTopEnt nm (Binding nm' sp inl pr tm r)
            let usedBndrs = Lens.toListOf globalIds (bindingTerm tmNorm)
            prevNorm <- mapVarEnv bindingId <$> Lens.use (extra.normalized)
            let toNormalize = filter (`notElemVarSet` topEnts)
                            $ filter (`notElemVarEnv` (extendVarEnv nm nm prevNorm)) usedBndrs
            return (toNormalize,(nm,tmNorm))
         else
           do
            -- Throw an error for unrepresentable topEntities and functions
            when (isTopEnt || isFunction) $
              let msg = $(curLoc) ++ [i|
                    This binder has a non-representable return type and can't be normalized:
                    #{showPpr' def{displayUniques=False\} nm'}
                    |]
              in throw (ClashException sp msg Nothing)

            -- But allow the compilation to proceed for nonrepresentable values.
            -- This can happen for example when GHC decides to create a toplevel binder
            -- for the ByteArray# inside of a Natural constant.
            -- (GHC-8.4 does this with tests/shouldwork/Numbers/Exp.hs)
            -- It will later be inlined by flattenCallTree.
            opts <- Lens.view debugOpts
            -- Which already-normalized binders reference this one? Without that,
            -- the trace below says nothing about where the offending binder came
            -- from.
            referers <-
              if dbg_invariants opts
                 then do
                   prevNorm <- Lens.use (extra.normalized)
                   pure [ showPpr (varName (bindingId b))
                        | b <- eltsVarEnv prevNorm
                        , nm `elem` Lens.toListOf globalIds (bindingTerm b)
                        ]
                 else pure []
            traceIf (dbg_invariants opts)
                    (concat [$(curLoc), "Expr belonging to bndr: ", nmS, " (:: "
                            , showPpr (coreTypeOf nm')
                            , ") has a non-representable return type."
                            , " Referenced by: "
                            , if null referers
                                 then "nothing normalized so far"
                                 else intercalate ", " referers
                            , ". Not normalizing:\n", showPpr tm] )
                    (return ([],(nm,(Binding nm' sp inl pr tm r))))


    Nothing -> error $ $(curLoc) ++ "Expr belonging to bndr: " ++ nmS ++ " not found"

-- | Check whether the cleaned up bindings are non-recursive. Errors when one of
-- the components is recursive, or when multiple components are mutually
-- recursive.
--
-- This check comes after 'cleanupGraph', because inlining a function can remove
-- a recursive call.
checkNonRecursive
  :: Id
  -- ^ Root of the call graph
  -> BindingMap
  -- ^ Bindings before 'cleanupGraph'. For recursive functions, 'cleanupGraph'
  -- drops bindings that are still used.
  -> BindingMap
  -- ^ Bindings after 'cleanupGraph'
  -> BindingMap
checkNonRecursive topEntity norm cleaned = case concat [bs | CyclicSCC bs <- sccs] of
  []  -> cleaned
  rcs -> error $ $(curLoc) ++ "Callgraph after normalization contains following recursive components: "
                   ++ show (vcat [ ppr a <> ppr b
                                 | Binding{bindingId=a, bindingTerm=b} <- rcs
                                 ])
 where
  sccs = stronglyConnComp
    [ (b, nm, UniqMap.keys used)
    | (nm, used) <- UniqMap.toList (callGraph bndrs topEntity)
    , Just b <- [UniqMap.lookup nm bndrs]
    ]
  bndrs = cleaned `unionVarEnv` norm

-- | Perform general \"clean up\" of the normalized (non-recursive) function
-- hierarchy. This includes:
--
--   * Inlining functions that simply \"wrap\" another function
cleanupGraph
  :: Id
  -> BindingMap
  -> NormalizeSession BindingMap
cleanupGraph topEntity norm
  | Just ct <- mkCallTree [] norm topEntity
  = do cache <- liftIO (IORef.newIORef UniqMap.empty)
       ctFlat <- flattenCallTree cache ct
       return (mkVarEnv $ snd $ callTreeToList [] ctFlat)
cleanupGraph _ norm = return norm

-- | Before inlining functions defined by the user, name variables made up by
-- GHC after the parameter of the function they are passed to. For example,
-- given:
--
-- > topEntity = \eta -> ... txStep s eta ...
-- > txStep = \s input -> ...
--
-- where GHC made up @eta@ when it eta-expanded @topEntity@, we rename @eta@ to
-- @input@. Once @txStep@ is inlined, @input@ would otherwise be gone from the
-- HDL. For top entities without a 'Clash.Annotations.TopEntity.Synthesize'
-- annotation this also names the ports.
--
-- Functions count as defined by the user when their binding has a source
-- location, i.e., when they were defined in a module compiled from source. We
-- don't take names from library functions: their parameters are often named
-- @x@ or @f@, which isn't an improvement over a name made up by GHC.
--
-- If a variable is passed to multiple user-defined functions, the first
-- application found determines its name.
nameArgsAfterParams ::
  -- | All bindings, used to find out which functions are defined by the user
  BindingMap ->
  -- | Functions that are about to be inlined, and their definitions
  [(Id, Term)] ->
  -- | Term the functions are inlined in
  Term ->
  Term
nameArgsAfterParams bndrs toInline tm
  | nullVarEnv renames = tm
  | otherwise = renameIds renames tm
 where
  userParams =
    mkVarEnv
      [ (f, lefts (fst (collectBndrs e)))
      | (f, e) <- toInline
      , Just b <- [lookupVarEnv f bndrs]
      , isGoodSrcSpan (bindingLoc b)
      ]

  renames = List.foldl' addRename emptyVarEnv (concat (walkTerm findArgs tm))

  addRename env (y, p)
    | y `elemVarEnv` env = env
    | otherwise = extendVarEnv y (rename y p) env

  findArgs t = case collectArgs t of
    (Var f, args) | Just params <- lookupVarEnv f userParams ->
      Just
        [ (y, p)
        | (Var y, p) <- zip (lefts args) params
        , isLocalId y
        , nameSort (varName y) == System
        , nameSort (varName p) == User
        ]
    _ -> Nothing

  rename y p =
    y {varName = (varName y) {nameOcc = nameOcc (varName p), nameSort = User}}

-- | A tree of identifiers and their bindings, with branches containing
-- additional bindings which are used. See "Clash.Driver.Types.Binding".
--
data CallTree
  = CLeaf   (Id, Binding Term)
  | CBranch (Id, Binding Term) [CallTree]

mkCallTree
  :: [Id]
  -- ^ Visited
  -> BindingMap
  -- ^ Global binders
  -> Id
  -- ^ Root of the call graph
  -> Maybe CallTree
mkCallTree visited bindingMap root
  | Just rootTm <- lookupVarEnv root bindingMap
  = let used   = Set.toList $ Lens.setOf globalIds $ (bindingTerm rootTm)
        other  = Maybe.mapMaybe (mkCallTree (root:visited) bindingMap) (filter (`notElem` visited) used)
    in  case used of
          [] -> Just (CLeaf   (root,rootTm))
          _  -> Just (CBranch (root,rootTm) other)
mkCallTree _ _ _ = Nothing

stripArgs
  :: [Id]
  -> [Id]
  -> [Either Term Type]
  -> Maybe [Either Term Type]
stripArgs _      (_:_) []   = Nothing
stripArgs allIds []    args = if any mentionsId args
                                then Nothing
                                else Just args
  where
    mentionsId t = not $ null (either (Lens.toListOf freeLocalIds) (const []) t
                              `intersect`
                              allIds)

stripArgs allIds (id_:ids) (Left (Var nm):args)
      | id_ == nm = stripArgs allIds ids args
      | otherwise = Nothing
stripArgs _ _ _ = Nothing

flattenNode
  :: CallTree
  -> NormalizeSession (Either CallTree ((Id,Term),[CallTree]))
flattenNode c@(CLeaf (_,(Binding _ _ spec _ _ _))) | isNoInline spec = return (Left c)
flattenNode c@(CLeaf (nm,(Binding _ _ _ _ e _))) = do
  isTopEntity <- elemVarSet nm <$> Lens.view topEntities
  if isTopEntity then return (Left c) else do
    tcm  <- Lens.view tcCache
    let norm = splitNormalized tcm e
    case norm of
      Right (ids,[(bId,bExpr)],_) -> do
        let (fun,args,ticks) = collectArgsTicks bExpr
        case stripArgs ids (reverse ids) (reverse args) of
          Just remainder | bId `notElemFreeVars` bExpr ->
               return (Right ((nm,mkApps (mkTicks fun ticks) (reverse remainder)),[]))
          _ -> return (Right ((nm,e),[]))
      _ -> return (Right ((nm,e),[]))
flattenNode b@(CBranch (_,(Binding _ _ spec _ _ _)) _) | isNoInline spec =
  return (Left b)
flattenNode b@(CBranch (nm,(Binding _ _ _ _ e _)) us) = do
  topEnts <- Lens.view topEntities
  if nm `elemVarSet` topEnts then return (Left b) else do
    tcm  <- Lens.view tcCache
    let norm = splitNormalized tcm e
    case norm of
      Right (ids,[(bId,bExpr)],_) -> do
        let (fun,args,ticks) = collectArgsTicks bExpr
            -- Netlist generation needs top entities with all their arguments,
            -- see 'etaExpandSyn'
            callsTopEntity = case fun of
              Var f -> f `elemVarSet` topEnts
              _ -> False
        case stripArgs ids (reverse ids) (reverse args) of
          Just remainder | bId `notElemFreeVars` bExpr, not callsTopEntity ->
               return (Right ((nm,mkApps (mkTicks fun ticks) (reverse remainder)),us))
          _ -> return (Right ((nm,e),us))
      _ -> do
        newInlineStrat <- Lens.view newInlineStrategy
        if newInlineStrat || isCheapFunction e
           then return (Right ((nm,e),us))
           else return (Left b)

-- | Flatten a 'CallTree', memoizing results by binder Id within one cleanup
-- pass. Without the cache, every binder reachable from the root is flattened
-- as many times as it appears in the (un-deduplicated) call tree.
flattenCallTree
  :: IORef.IORef (UniqMap CallTree)
  -- ^ Memo cache, keyed by binder Id. Local to one 'cleanupGraph' call.
  -> CallTree
  -> NormalizeSession CallTree
flattenCallTree _ c@(CLeaf _) = return c
flattenCallTree cache (CBranch (nm,(Binding nm' sp inl pr tm r)) used) = do
  -- XXX: Careful! If you ever add concurrency, this will have to be changed to
  --      account for multiple workers.
  cached <- liftIO (UniqMap.lookup nm <$> IORef.readIORef cache)
  case cached of
    Just ct -> pure ct
    Nothing -> do
      ct <- doFlatten
      liftIO (IORef.modifyIORef' cache (UniqMap.insert nm ct))
      pure ct
 where
  doFlatten = do
   flattenedUsed   <- mapM (flattenCallTree cache) used
   (newUsed,il_ct) <- partitionEithers <$> mapM flattenNode flattenedUsed
   bndrs <- Lens.use bindings
   let (toInline,il_used) = unzip il_ct
       subst = extendGblSubstList (mkSubst emptyInScopeSet) toInline
   newExpr <- case toInline of
     [] -> return tm
     _  -> do
       let tm0 = nameArgsAfterParams bndrs toInline tm
           tm1 = substTm "flattenCallTree.flattenExpr" subst tm0

       -- NB: When -fclash-debug-history is on, emit binary data holding the recorded rewrite steps
       opts <- Lens.view debugOpts
       let rewriteHistFile = dbg_historyFile opts
       when (Maybe.isJust rewriteHistFile) $
         liftIO
           $ BS.appendFile (Maybe.fromJust rewriteHistFile)
           $ BL.toStrict
           $ encode RewriteStep
               { t_ctx    = []
               , t_name   = "INLINE"
               , t_bndrS  = showPpr (varName nm')
               , t_before = tm
               , t_after  = tm1
               }
       rewriteExpr ("flattenExpr",flatten) (showPpr nm, tm1) (nm', sp)
   let allUsed = newUsed ++ concat il_used
   -- inline all components when the resulting expression after flattening
   -- is still considered "cheap". This happens often at the topEntity which
   -- wraps another functions and has some selectors and data-constructors.
   if not (isNoInline inl) && isCheapFunction newExpr
      then do
         let (toInline',allUsed') = unzip (map goCheap allUsed)
             subst' = extendGblSubstList (mkSubst emptyInScopeSet)
                                         (Maybe.catMaybes toInline')
         let tm1 = substTm "flattenCallTree.flattenCheap" subst' newExpr
         newExpr' <- rewriteExpr ("flattenCheap",flatten) (showPpr nm, tm1) (nm', sp)
         return (CBranch (nm,(Binding nm' sp inl pr newExpr' r)) (concat allUsed'))
      else return (CBranch (nm,(Binding nm' sp inl pr newExpr r)) allUsed)

  -- The flattening strategy is described in Clash.Normalize.Strategy.Spec.
  flatten = $(compileStrategy flattenSpec)

  goCheap c@(CLeaf   (nm2,(Binding _ _ inl2 _ e _)))
    | isNoInline inl2  = (Nothing     ,[c])
    | otherwise        = (Just (nm2,e),[])
  goCheap c@(CBranch (nm2,(Binding _ _ inl2 _ e _)) us)
    | isNoInline inl2  = (Nothing, [c])
    | otherwise        = (Just (nm2,e),us)

callTreeToList :: [Id] -> CallTree -> ([Id], [(Id, Binding Term)])
callTreeToList visited (CLeaf (nm,bndr))
  | nm `elem` visited = (visited,[])
  | otherwise         = (nm:visited,[(nm,bndr)])
callTreeToList visited (CBranch (nm,bndr) used)
  | nm `elem` visited = (visited,[])
  | otherwise         = (visited',(nm,bndr):(concat others))
  where
    (visited',others) = mapAccumL callTreeToList (nm:visited) used
