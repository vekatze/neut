module Kernel.Elaborate.Internal.EnsureAffinity
  ( Handle,
    new,
    ensureAffinity,
  )
where

import App.App (App)
import App.Run (raiseCritical)
import Control.Comonad.Cofree
import Control.Lens (Bifunctor (bimap))
import Control.Monad
import Control.Monad.IO.Class
import Data.HashMap.Strict qualified as Map
import Data.IORef
import Data.IntMap qualified as IntMap
import Data.Maybe (catMaybes)
import Data.Set qualified as S
import Kernel.Common.Handle.Global.Data qualified as Data
import Kernel.Common.Handle.Global.OptimizableData qualified as OptimizableData
import Kernel.Common.Handle.Global.WeakTypeDef qualified as WeakTypeDef
import Kernel.Common.OptimizableData
import Kernel.Common.OptimizableData qualified as OD
import Kernel.Elaborate.Handle qualified as Elaborate
import Kernel.Elaborate.Stuck qualified as Stuck
import Language.Common.Attr.Lam qualified as AttrL
import Language.Common.Binder
import Language.Common.DataInfo qualified as DI
import Language.Common.DecisionTree qualified as DT
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.Ident
import Language.Common.Ident.Reify
import Language.Common.LamKind qualified as LK
import Language.Common.LowMagic qualified as LM
import Language.Common.Magic qualified as M
import Language.Common.PiKind qualified as PK
import Language.Common.VarKind qualified as VK
import Language.Term.FreeVarsWithHints (freeTermVarsWithHints)
import Language.Term.Term qualified as TM
import Language.Term.Weaken (weakenType)
import Language.WeakTerm.Subst qualified as Subst
import Language.WeakTerm.WeakTerm qualified as WT
import Logger.Hint
import Logger.Log qualified as L
import Logger.LogLevel qualified as L

type AffineConstraint =
  (TM.Type, TM.Type)

type WeakAffineConstraint =
  (WT.WeakType, WT.WeakType)

type VarEnv = IntMap.IntMap (VK.VarKind, TM.Type)

data Handle = Handle
  { elaborateHandle :: Elaborate.Handle,
    varEnv :: VarEnv,
    foundVarSetRef :: IORef (IntMap.IntMap Bool),
    markedCopyBinderListRef :: IORef [(Hint, Ident, TM.Type)],
    mustPerformExpCheck :: Bool
  }

new :: Elaborate.Handle -> IO Handle
new elaborateHandle = do
  foundVarSetRef <- liftIO $ newIORef IntMap.empty
  markedCopyBinderListRef <- liftIO $ newIORef []
  let mustPerformExpCheck = True
  let varEnv = IntMap.empty
  return $ Handle {..}

ensureAffinity :: Handle -> TM.Term -> App [L.Log]
ensureAffinity h e = do
  cs <- analyze h e
  logs <- synthesize h $ map (bimap weakenType weakenType) cs
  markedCopyLogs <- checkMarkedCopyBinders h
  return $ logs ++ markedCopyLogs

checkMarkedCopyBinders :: Handle -> App [L.Log]
checkMarkedCopyBinders h = do
  foundVarSet <- liftIO $ readIORef $ foundVarSetRef h
  markedCopyBinderList <- liftIO $ readIORef $ markedCopyBinderListRef h
  fmap concat $ forM (reverse markedCopyBinderList) $ \(m, x, t) -> do
    if not $ IntMap.findWithDefault False (toInt x) foundVarSet
      then return [L.newLog m L.Error $ "The variable `" <> toText x <> "` is not copied, so it must not be marked with `!`"]
      else do
        let weakType = weakenType t
        copyErrorList <- simplifyAffine h S.empty (weakType, weakType)
        if null copyErrorList
          then return [L.newLog m L.Error $ "The variable `" <> toText x <> "` can be copied for free, so it must not be marked with `!`"]
          else return []

registerMarkedCopyBinder :: Handle -> BinderF TM.Type -> App ()
registerMarkedCopyBinder h (mx, k, x, t) =
  when (VK.isMarkedCopy k) $
    liftIO $
      modifyIORef' (markedCopyBinderListRef h) ((mx, x, t) :)

extendHandle :: BinderF TM.Type -> Handle -> Handle
extendHandle (_, k, x, t) h = do
  h {varEnv = IntMap.insert (toInt x) (k, t) (varEnv h)}

extendHandle' :: [BinderF TM.Type] -> Handle -> Handle
extendHandle' mxts h = do
  case mxts of
    [] ->
      h
    mxt : rest ->
      extendHandle mxt (extendHandle' rest h)

mergeVarSet :: IntMap.IntMap Bool -> IntMap.IntMap Bool -> IntMap.IntMap Bool
mergeVarSet set1 set2 = do
  IntMap.unionWith (||) set1 set2

isExistingVar :: Ident -> Handle -> IO (Maybe Bool)
isExistingVar i h = do
  foundVarSet <- readIORef $ foundVarSetRef h
  return $ IntMap.lookup (toInt i) foundVarSet

insertVar :: Ident -> Handle -> IO ()
insertVar i h = do
  modifyIORef' (foundVarSetRef h) $ IntMap.insert (toInt i) False

insertRelevantVar :: Ident -> Handle -> IO ()
insertRelevantVar i h = do
  modifyIORef' (foundVarSetRef h) $ IntMap.insert (toInt i) True

cloneHandle :: Handle -> IO Handle
cloneHandle h = do
  foundVarSet <- readIORef $ foundVarSetRef h
  foundVarSetRef <- newIORef foundVarSet
  let mustPerformExpCheck = True
  return $ h {foundVarSetRef, mustPerformExpCheck}

deactivateExpCheck :: Handle -> Handle
deactivateExpCheck h =
  h {mustPerformExpCheck = False}

analyzeVar :: Handle -> Hint -> Ident -> App [AffineConstraint]
analyzeVar h m x = do
  if not (mustPerformExpCheck h)
    then return []
    else do
      varKind <- lookupVarKindOrCritical (varEnv h) m x
      boolOrNone <- liftIO $ isExistingVar x h
      case boolOrNone of
        Nothing -> do
          liftIO $ insertVar x h
          return []
        Just alreadyRegistered ->
          if alreadyRegistered
            then return []
            else do
              liftIO $ insertRelevantVar x h
              if VK.canCopy varKind
                then return []
                else do
                  _ :< t <- lookupTypeEnvOrCritical (varEnv h) m x
                  return [(m :< t, m :< t)]

analyze :: Handle -> TM.Term -> App [AffineConstraint]
analyze h term = do
  case term of
    m :< TM.Var x -> do
      analyzeVar h m x
    _ :< TM.VarGlobal {} -> do
      return []
    m :< TM.PiIntro (AttrL.Attr {lamKind}) impParams expParams defaultParams e -> do
      let ds = map snd defaultParams
      case lamKind of
        LK.Fix _ isDestinationPassing (mx, _k, x, codType) -> do
          (cs1, h') <- analyzeBinder h (impParams ++ expParams)
          let piKind = PK.makeFunctionKind False isDestinationPassing
          let piType = m :< TM.Pi piKind impParams expParams (map fst defaultParams) codType
          liftIO $ insertRelevantVar x h'
          let hSelf = extendHandle (mx, VK.normal, x, piType) h'
          (cs2, h'') <- analyzeBinder hSelf (map fst defaultParams)
          cs3 <- concat <$> mapM (analyze h'') ds
          cs4 <- analyzeType h'' codType
          cs5 <- analyze h'' e
          css <- forM (freeTermVarsWithHints term) $ uncurry (analyzeVar h)
          return $ cs1 ++ cs2 ++ cs3 ++ cs4 ++ cs5 ++ concat css
        LK.Normal _ _ codType -> do
          (cs1, h') <- analyzeBinder h (impParams ++ expParams)
          (cs2, h'') <- analyzeBinder h' (map fst defaultParams)
          cs3 <- concat <$> mapM (analyze h'') ds
          cs4 <- analyzeType h'' codType
          cs5 <- analyze h'' e
          return $ cs1 ++ cs2 ++ cs3 ++ cs4 ++ cs5
    _ :< TM.PiElim _ _ e impArgs expArgs defaultArgs -> do
      cs <- analyze h e
      css1 <- mapM (analyzeType h) impArgs
      css2 <- mapM (analyze h) expArgs
      css3 <- mapM (analyze h) (catMaybes defaultArgs)
      return $ cs ++ concat css1 ++ concat css2 ++ concat css3
    _ :< TM.DataIntro _ _ dataArgs consImpArgs consArgs -> do
      css1 <- mapM (analyzeType $ deactivateExpCheck h) (dataArgs ++ consImpArgs)
      css2 <- mapM (analyze $ deactivateExpCheck h) consArgs
      return $ concat css1 ++ concat css2
    m :< TM.DataElim _ _ oets tree -> do
      let (os, es, ts) = unzip3 oets
      cs1 <- concat <$> mapM (analyze h) es
      cs2 <- concat <$> mapM (analyzeType h) ts
      let mots = zipWith (\o t -> (m, VK.normal, o, t)) os ts
      cs3 <- analyzeDecisionTree (extendHandle' mots h) tree
      return $ cs1 ++ cs2 ++ cs3
    _ :< TM.BoxIntro _ letSeq e -> do
      (cs1, h') <- analyzeLet h letSeq
      cs2 <- analyze h' e
      return $ cs1 ++ cs2
    _ :< TM.BoxIntroLift t e -> do
      cs1 <- analyzeType h t
      cs2 <- analyze h e
      return $ cs1 ++ cs2
    _ :< TM.EmbedIntro e -> do
      analyze h e
    _ :< TM.BoxElim _ castSeq mxt e1 uncastSeq e2 -> do
      (cs, h') <- analyzeLet h $ castSeq ++ [(mxt, e1)] ++ uncastSeq
      cs' <- analyze h' e2
      return $ cs ++ cs'
    _ :< TM.CodeIntro _ e -> do
      analyze h e
    _ :< TM.CodeElim _ e -> do
      analyze h e
    _ :< TM.TauIntro ty -> do
      analyzeType h ty
    _ :< TM.TauElim _ (mx, _, x) e1 e2 -> do
      let mxt = (mx, VK.normal, x, mx :< TM.Tau)
      (cs1, h') <- analyzeLet h [(mxt, e1)]
      cs2 <- analyze h' e2
      return $ cs1 ++ cs2
    _ :< TM.Let mxt e1 e2 -> do
      (cs1, h') <- analyzeLet h [(mxt, e1)]
      cs2 <- analyze h' e2
      return $ cs1 ++ cs2
    _ :< TM.Invoke _ body -> do
      analyze h body
    _ :< TM.Prim {} -> do
      return []
    _ :< TM.Magic _ magic -> do
      case magic of
        M.LowMagic lowMagic ->
          case lowMagic of
            LM.Cast from to value -> do
              cs0 <- analyzeType h from
              cs1 <- analyzeType h to
              cs2 <- analyze h value
              return $ cs0 ++ cs1 ++ cs2
            LM.Store _ _ e1 e2 -> do
              cs2 <- analyze h e1
              cs3 <- analyze h e2
              return $ cs2 ++ cs3
            LM.Load _ e -> do
              cs1 <- analyze h e
              return cs1
            LM.Shift pointer offset -> do
              cs1 <- analyze h pointer
              cs2 <- analyze h offset
              return $ cs1 ++ cs2
            LM.Alloca _ size -> do
              cs1 <- analyze h size
              return cs1
            LM.External _ _ _ es ets -> do
              let args = es ++ map fst ets
              css <- concat <$> mapM (analyze h) args
              return css
            LM.Global {} -> do
              return []
            LM.OpaqueValue e ->
              analyze h e
            LM.CallType func arg1 arg2 arg3 -> do
              cs1 <- analyze h func
              cs2 <- analyze h arg1
              cs3 <- analyze h arg2
              cs4 <- analyze h arg3
              return $ cs1 ++ cs2 ++ cs3 ++ cs4
        M.Calloc sizeType num size -> do
          cs1 <- analyzeType h sizeType
          cs2 <- analyze h num
          cs3 <- analyze h size
          return $ cs1 ++ cs2 ++ cs3
        M.Malloc sizeType size -> do
          cs1 <- analyzeType h sizeType
          cs2 <- analyze h size
          return $ cs1 ++ cs2
        M.MallocOpaque sizeType size -> do
          cs1 <- analyzeType h sizeType
          cs2 <- analyze h size
          return $ cs1 ++ cs2
        M.Realloc sizeType ptr size -> do
          cs1 <- analyzeType h sizeType
          cs2 <- analyze h ptr
          cs3 <- analyze h size
          return $ cs1 ++ cs2 ++ cs3
        M.Free unitType ptr -> do
          cs1 <- analyzeType h unitType
          cs2 <- analyze h ptr
          return $ cs1 ++ cs2
        M.InspectType _ typeValueExpr typeExpr -> do
          cs1 <- analyzeType h typeValueExpr
          cs2 <- analyzeType h typeExpr
          return $ cs1 ++ cs2
        M.EqType _ typeExpr1 typeExpr2 -> do
          cs1 <- analyzeType h typeExpr1
          cs2 <- analyzeType h typeExpr2
          return $ cs1 ++ cs2
        M.ShowType typeExpr -> do
          analyzeType h typeExpr
        M.TextCons rune text -> do
          cs1 <- analyze h rune
          cs2 <- analyze h text
          return $ cs1 ++ cs2
        M.TextUncons _ text -> do
          analyze h text
        M.MakeSwitch _ key fallback clauses -> do
          cs1 <- analyze h key
          cs2 <- analyze h fallback
          cs3 <- analyze h clauses
          return $ cs1 ++ cs2 ++ cs3
        M.FreeVariables _ code -> do
          analyze h code
        M.CompileError msg -> do
          analyze h msg
        M.GetOriginFileName ->
          return []
        M.GetOriginLine ->
          return []
        M.GetOriginColumn ->
          return []

analyzeType :: Handle -> TM.Type -> App [AffineConstraint]
analyzeType h ty =
  case ty of
    _ :< TM.Tau ->
      return []
    _ :< TM.TyVar {} ->
      return []
    _ :< TM.TyVarGlobal {} ->
      return []
    _ :< TM.TyApp t args -> do
      cs0 <- analyzeType h t
      css <- mapM (analyzeType h) args
      return $ cs0 ++ concat css
    _ :< TM.Pi _ impParams expParams defaultParams t -> do
      (cs1, h') <- analyzeTypeBinder h impParams
      css <- mapM (analyzeType h') $ map getBinderType (expParams ++ defaultParams) ++ [t]
      return $ cs1 ++ concat css
    _ :< TM.Data _ _ es -> do
      css <- mapM (analyzeType $ deactivateExpCheck h) es
      return $ concat css
    _ :< TM.Box t -> do
      analyzeType h t
    _ :< TM.BoxNoema t -> do
      analyzeType h t
    _ :< TM.Embed t -> do
      analyzeType h t
    _ :< TM.Code t -> do
      analyzeType h t
    _ :< TM.PrimType {} ->
      return []
    _ :< TM.Void ->
      return []
    _ :< TM.Resource _ _ -> do
      return []

analyzeBinder ::
  Handle ->
  [BinderF TM.Type] ->
  App ([AffineConstraint], Handle)
analyzeBinder h binder =
  case binder of
    [] -> do
      return ([], h)
    (mxt@(mx, k, x, t) : xts) -> do
      registerMarkedCopyBinder h mxt
      cs <- analyzeType h t
      (cs', h') <- analyzeBinder (extendHandle (mx, k, x, t) h) xts
      return (cs ++ cs', h')

analyzeTypeBinder ::
  Handle ->
  [BinderF TM.Type] ->
  App ([AffineConstraint], Handle)
analyzeTypeBinder h binder =
  case binder of
    [] -> do
      return ([], h)
    (mx, k, x, t) : xts -> do
      cs <- analyzeType h t
      (cs', h') <- analyzeTypeBinder (extendHandle (mx, k, x, t) h) xts
      return (cs ++ cs', h')

analyzeLet ::
  Handle ->
  [(BinderF TM.Type, TM.Term)] ->
  App ([AffineConstraint], Handle)
analyzeLet h xtes =
  case xtes of
    [] ->
      return ([], h)
    (mxt@(m, k, x, t), e) : rest -> do
      registerMarkedCopyBinder h mxt
      cs0 <- analyzeType h t
      cs1 <- analyze h e
      (cs', h') <- analyzeLet (extendHandle (m, k, x, t) h) rest
      return (cs0 ++ cs1 ++ cs', h')

lookupTypeEnvOrCritical :: VarEnv -> Hint -> Ident -> App TM.Type
lookupTypeEnvOrCritical varEnv m x =
  case IntMap.lookup (toInt x) varEnv of
    Just (_, t) ->
      return t
    Nothing ->
      raiseCritical m $
        "Kernel.Elaborate.Internal.EnsureAffinity.lookupTypeEnvOrCritical: the type of the variable `"
          <> toText' x
          <> "` is not registered in the type environment"

lookupVarKindOrCritical :: VarEnv -> Hint -> Ident -> App VK.VarKind
lookupVarKindOrCritical varEnv m x =
  case IntMap.lookup (toInt x) varEnv of
    Just (k, _) ->
      return k
    Nothing ->
      raiseCritical m $
        "Kernel.Elaborate.Internal.EnsureAffinity.lookupVarKindOrCritical: the kind of the variable `"
          <> toText' x
          <> "` is not registered in the type environment"

analyzeDecisionTree ::
  Handle ->
  DT.DecisionTree TM.Type TM.Term ->
  App [AffineConstraint]
analyzeDecisionTree h tree =
  case tree of
    DT.Leaf _ letSeq body -> do
      (cs1, h') <- analyzeLet h letSeq
      cs2 <- analyze h' body
      return $ cs1 ++ cs2
    DT.Unreachable -> do
      return []
    DT.Switch (_, cursorType) caseList -> do
      cs1 <- analyzeType h cursorType
      cs2 <- analyzeClauseList h caseList
      return $ cs1 ++ cs2

analyzeClauseList ::
  Handle ->
  DT.CaseList TM.Type TM.Term ->
  App [AffineConstraint]
analyzeClauseList h (fallbackClause, caseList) = do
  newVarSetRef <- liftIO $ newIORef IntMap.empty
  css <- forM caseList $ \c -> do
    h' <- liftIO $ cloneHandle h
    cs <- analyzeCase h' c
    branchVarSet <- liftIO $ readIORef $ foundVarSetRef h'
    liftIO $ modifyIORef' newVarSetRef $ mergeVarSet branchVarSet
    return cs
  cs <- analyzeDecisionTree h fallbackClause
  fallbackVarSet <- liftIO $ readIORef $ foundVarSetRef h
  liftIO $ modifyIORef' newVarSetRef $ mergeVarSet fallbackVarSet
  newVarSet <- liftIO $ readIORef newVarSetRef
  liftIO $ writeIORef (foundVarSetRef h) newVarSet
  return $ cs ++ concat css

analyzeCase ::
  Handle ->
  DT.Case TM.Type TM.Term ->
  App [AffineConstraint]
analyzeCase h decisionCase = do
  case decisionCase of
    DT.LiteralCase _ _ cont -> do
      analyzeDecisionTree h cont
    DT.ConsCase (DT.ConsCaseRecord {..}) -> do
      let (es1, ts1) = unzip dataArgs
      cs1 <- concat <$> mapM (analyzeType h) (es1 ++ ts1)
      (cs2, h') <- analyzeBinder h consBinders
      cs3 <- analyzeDecisionTree h' cont
      return $ cs1 ++ cs2 ++ cs3

synthesize :: Handle -> [WeakAffineConstraint] -> App [L.Log]
synthesize h cs = do
  errorList <- concat <$> mapM (simplifyAffine h S.empty) cs
  return $ map constructErrorMessageAffine errorList

newtype AffineConstraintError
  = AffineConstraintError WT.WeakType

constructErrorMessageAffine :: AffineConstraintError -> L.Log
constructErrorMessageAffine (AffineConstraintError t) =
  L.newLog (WT.getTypeHint t) L.Error "Variable must be marked with `!` to be copyable"

simplifyAffine ::
  Handle ->
  S.Set DD.DefiniteDescription ->
  WeakAffineConstraint ->
  App [AffineConstraintError]
simplifyAffine h dataNameSet (t, orig@(m :< _)) = do
  case t of
    _ :< WT.Tau -> do
      return []
    _ :< WT.Data _ dataName dataArgs -> do
      optDataOrNone <- liftIO $ lookupOptimizableData h dataName
      case optDataOrNone of
        Just OD.Enum -> do
          return []
        Just OD.Unary -> do
          let dataNameSet' = S.insert dataName dataNameSet
          constraintsFromDataArgs <- fmap concat $ forM dataArgs $ \dataArg ->
            simplifyAffine h dataNameSet' (dataArg, orig)
          dataConsParamsList <-
            if S.member dataName dataNameSet
              then return []
              else instantiateConsParamsList h m dataName dataArgs
          constraintsFromDataConsArgs <- fmap concat $ forM dataConsParamsList $ \dataConsParams -> do
            fmap concat $ forM dataConsParams $ \(_, _, _, consParamType) -> do
              simplifyAffine h dataNameSet' (consParamType, orig)
          return $ constraintsFromDataArgs ++ constraintsFromDataConsArgs
        _ -> do
          return [AffineConstraintError orig]
    _ :< WT.Box tBox ->
      simplifyAffine h dataNameSet (tBox, orig)
    _ :< WT.BoxNoema {} ->
      return []
    _ :< WT.Embed {} ->
      return []
    _ :< WT.Code tCode ->
      simplifyAffine h dataNameSet (tCode, orig)
    _ :< WT.PrimType {} -> do
      return []
    _ -> do
      defMap <- liftIO $ WeakTypeDef.get (Elaborate.weakTypeDefHandle (elaborateHandle h))
      case Stuck.asStuckType t of
        Just (Stuck.VarGlobal dd, evalCtx)
          | Just lam <- Map.lookup dd defMap -> do
              mt'' <- liftIO $ Stuck.resume (Elaborate.substHandle (elaborateHandle h)) lam evalCtx
              case mt'' of
                Just t'' -> do
                  simplifyAffine h dataNameSet (t'', orig)
                Nothing -> do
                  return [AffineConstraintError orig]
        _ -> do
          return [AffineConstraintError orig]

substConsParams :: Handle -> Subst.TypeSubst -> [BinderF WT.WeakType] -> App [BinderF WT.WeakType]
substConsParams h sub consParams =
  forM consParams $ \(m, k, x, t) -> do
    t' <- liftIO $ Subst.substType (Elaborate.substHandle (elaborateHandle h)) sub t
    return (m, k, x, t')

instantiateConsParamsList ::
  Handle ->
  Hint ->
  DD.DefiniteDescription ->
  [WT.WeakType] ->
  App [[BinderF WT.WeakType]]
instantiateConsParamsList h m dataName dataArgs = do
  DI.DataInfo {DI.dataParams = dataParams, DI.consInfoList = consInfoList} <-
    Data.lookupWeakOrCritical (Elaborate.dataHandle (elaborateHandle h)) m dataName
  if length dataParams == length dataArgs
    then do
      let sub = Subst.makeTypeSubst (map getBinderIdent dataParams) dataArgs
      mapM (substConsParams h sub . DI.consParams) consInfoList
    else
      raiseCritical m $
        "Could not instantiate the constructors of `" <> DD.reify dataName <> "` due to arity mismatch"

lookupOptimizableData :: Handle -> DD.DefiniteDescription -> IO (Maybe OptimizableData)
lookupOptimizableData h dd = do
  OptimizableData.lookup (Elaborate.optDataHandle (elaborateHandle h)) dd
