{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Use tuple-section" #-}

module Kernel.Clarify.Clarify
  ( Handle,
    new,
    MainHandle,
    newMain,
    clarify,
    clarifyEntryPoint,
  )
where

import App.App (App)
import App.Run (raiseCritical, raiseCritical')
import Console.ReportMode qualified as Report
import Control.Comonad.Cofree
import Control.Monad
import Control.Monad.IO.Class (MonadIO (liftIO))
import Data.Containers.ListUtils (nubOrd)
import Data.HashMap.Strict qualified as Map
import Data.IORef
import Data.IntMap qualified as IntMap
import Data.Maybe
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Gensym.Gensym qualified as Gensym
import Gensym.Handle qualified as Gensym
import Kernel.Clarify.Internal.Handle.AuxEnv qualified as AuxEnv
import Kernel.Clarify.Internal.Linearize qualified as Linearize
import Kernel.Clarify.Internal.Sigma qualified as Sigma
import Kernel.Clarify.Internal.Utility (toCopyAppWith)
import Kernel.Clarify.Internal.Utility qualified as Utility
import Kernel.Common.CreateGlobalHandle qualified as Global
import Kernel.Common.Handle.Global.Data qualified as Data
import Kernel.Common.Handle.Global.ImportedTypeDefCache qualified as ImportedTypeDefCache
import Kernel.Common.Handle.Global.ModulePath qualified as ModulePath
import Kernel.Common.Handle.Global.OptimizableData qualified as OptimizableData
import Kernel.Common.Handle.Global.Platform qualified as Platform
import Kernel.Common.Handle.Global.Resource qualified as Resource
import Kernel.Common.Handle.Global.Type qualified as Type
import Kernel.Common.Handle.Global.TypeDef qualified as TypeDef
import Kernel.Common.OptimizableData qualified as OD
import Kernel.Common.StorageWidth qualified as StorageWidth
import Kernel.Common.Trace qualified as Trace
import Language.Common.Arity qualified as Arity
import Language.Common.Attr.DataIntro qualified as AttrDI
import Language.Common.Attr.Lam qualified as AttrL
import Language.Common.Attr.VarGlobal qualified as AttrVG
import Language.Common.BaseLowType qualified as BLT
import Language.Common.Binder
import Language.Common.CallConv qualified as CC
import Language.Common.CellLayout qualified as CL
import Language.Common.CreateSymbol qualified as Gensym
import Language.Common.DataInfo qualified as DI
import Language.Common.DataSize qualified as DS
import Language.Common.DecisionTree qualified as DT
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.Discriminant qualified as D
import Language.Common.Ident
import Language.Common.Ident.Reify qualified as Ident
import Language.Common.Literal qualified as L
import Language.Common.LowMagic qualified as LM
import Language.Common.Magic qualified as M
import Language.Common.Noema qualified as N
import Language.Common.Opacity (isOpaque)
import Language.Common.Opacity qualified as O
import Language.Common.PrimNumSize qualified as PNS
import Language.Common.PrimOp
import Language.Common.PrimType qualified as PT
import Language.Common.Rune qualified as RU
import Language.Common.SlotSize
import Language.Common.StmtKind qualified as SK
import Language.Common.VarKind qualified as VK
import Language.Comp.Comp qualified as C
import Language.Comp.CreateVar qualified as Gensym
import Language.Comp.EnumCase qualified as EC
import Language.Comp.Reduce qualified as Reduce
import Language.Comp.Selector qualified as Selector
import Language.Comp.Subst qualified as CompSubst
import Language.Term.Chain (nubFreeVariables)
import Language.Term.Chain qualified as TM
import Language.Term.DataInfo qualified as DataInfo
import Language.Term.FreeVars (freeVars)
import Language.Term.FromPrimNum
import Language.Term.PrimValue qualified as PV
import Language.Term.Stmt (Stmt, StmtF (..), isEmittedStmt)
import Language.Term.Subst qualified as Subst
import Language.Term.Term qualified as TM
import Language.Term.TraceID (noTrace)
import Language.WeakTerm.WeakTerm qualified as WT
import Logger.Debug qualified as Logger
import Logger.Handle qualified as Logger
import Logger.Hint

data Handle = Handle
  { gensymHandle :: Gensym.Handle,
    modulePathMap :: ModulePath.ModulePathMap,
    linearizeHandle :: Linearize.Handle,
    utilityHandle :: Utility.Handle,
    auxEnvHandle :: AuxEnv.Handle,
    sigmaHandle :: Sigma.Handle,
    dataHandle :: Data.Handle,
    optDataHandle :: OptimizableData.Handle,
    substHandle :: Subst.Handle,
    typeHandle :: Type.Handle,
    typeDefHandle :: TypeDef.Handle,
    importedTypeDefCacheHandle :: ImportedTypeDefCache.Handle,
    dataSize :: DS.DataSize,
    localNameSupplyRef :: IORef (Map.HashMap DD.DefiniteDescription Int),
    traceConfig :: Trace.Config,
    loggerHandle :: Logger.Handle
  }

data Context = Context
  { typeEnv :: TM.TypeEnv,
    localClosures :: IntMap.IntMap ClosureShape,
    currentFunction :: DD.DefiniteDescription
  }

data ClosureShape = ClosureShape
  { shapeName :: DD.DefiniteDescription,
    shapeFreeVars :: [BinderF TM.Type],
    shapeParams :: [BinderF TM.Type],
    shapeDestCodType :: Maybe TM.Type,
    shapeEnvLayout :: CL.CellLayout,
    shapeEnv :: [(Ident, C.Comp)],
    shapeEnvMux :: C.Value
  }

newContext :: DD.DefiniteDescription -> Context
newContext currentFunction =
  Context {typeEnv = IntMap.empty, localClosures = IntMap.empty, currentFunction}

chainEnv :: Context -> TM.ChainEnv
chainEnv context =
  TM.ChainEnv
    { TM.typeEnv = typeEnv context,
      TM.lookupLocalFunction = \x -> shapeFreeVars <$> IntMap.lookup (Ident.toInt x) (localClosures context)
    }

insertLocalFunction :: Ident -> ClosureShape -> Context -> Context
insertLocalFunction x shape context =
  context {localClosures = IntMap.insert (Ident.toInt x) shape (localClosures context)}

extendContext :: [BinderF TM.Type] -> Context -> Context
extendContext xts context =
  context {typeEnv = TM.insTypeEnv xts (typeEnv context)}

setCurrentFunction :: DD.DefiniteDescription -> Context -> Context
setCurrentFunction currentFunction context =
  context {currentFunction}

new :: Gensym.Handle -> Global.Handle -> Trace.Config -> IO Handle
new gensymHandle (Global.Handle {..}) traceConfig = do
  modulePathMap <- ModulePath.get modulePathHandle
  auxEnvHandle <- AuxEnv.new
  let dataSize = Platform.getDataSize platformHandle
  let substHandle = Subst.new gensymHandle
  let compSubstHandle = CompSubst.new gensymHandle
  let utilityHandle = Utility.new gensymHandle compSubstHandle auxEnvHandle
  let linearizeHandle = Linearize.new gensymHandle utilityHandle
  let sigmaHandle = Sigma.new gensymHandle linearizeHandle utilityHandle dataSize
  localNameSupplyRef <- newIORef Map.empty
  return $ Handle {..}

newReduceOnlyHandle :: Handle -> IO Handle
newReduceOnlyHandle h = do
  auxEnvHandle' <- AuxEnv.new
  let gensymHandle' = gensymHandle h
  let compSubstHandle = CompSubst.new gensymHandle'
  let utilityHandle' = Utility.new gensymHandle' compSubstHandle auxEnvHandle'
  let linearizeHandle' = Linearize.new gensymHandle' utilityHandle'
  let sigmaHandle' = Sigma.new gensymHandle' linearizeHandle' utilityHandle' (dataSize h)
  return $
    Handle
      { gensymHandle = gensymHandle',
        modulePathMap = modulePathMap h,
        linearizeHandle = linearizeHandle',
        utilityHandle = utilityHandle',
        auxEnvHandle = auxEnvHandle',
        sigmaHandle = sigmaHandle',
        dataHandle = dataHandle h,
        optDataHandle = optDataHandle h,
        substHandle = substHandle h,
        typeHandle = typeHandle h,
        typeDefHandle = typeDefHandle h,
        importedTypeDefCacheHandle = importedTypeDefCacheHandle h,
        dataSize = dataSize h,
        localNameSupplyRef = localNameSupplyRef h,
        traceConfig = traceConfig h,
        loggerHandle = loggerHandle h
      }

newAuxReduceHandle :: Gensym.Handle -> C.DefMap -> IO Reduce.Handle
newAuxReduceHandle gensymHandle defMap = do
  let compSubstHandle = CompSubst.new gensymHandle
  return $ Reduce.new compSubstHandle defMap

clarify :: Handle -> [Stmt] -> App ([C.CompStmt], [C.CompStmt], C.DefMap)
clarify h stmtList = do
  let filteredStmtList = filter isEmittedStmt stmtList
  (stmtList', auxEnv) <- do
    stmtList' <- mapM (clarifyStmt h) filteredStmtList
    auxEnv <- liftIO $ AuxEnv.toCompStmtList <$> AuxEnv.get (auxEnvHandle h)
    return (stmtList', auxEnv)
  liftIO $ mapM_ (reportTrace h Report.PreCompPhase "precomp") (stmtList' ++ auxEnv)
  baseAuxEnv <- liftIO $ makeBaseAuxEnv (sigmaHandle h)
  importedTypeDefList <- clarifyImportedTypeDefList h filteredStmtList
  let inlineableTypeDefList = mapMaybe inlineableTypeDef $ zip filteredStmtList stmtList'
  let defMap = C.toDefMap (importedTypeDefList ++ inlineableTypeDefList ++ auxEnv ++ baseAuxEnv)
  auxReduceHandle <- liftIO $ newAuxReduceHandle (gensymHandle h) defMap
  stmtList'' <- forM stmtList' $ \stmt -> do
    case stmt of
      C.Def x opacity params e -> do
        e' <- liftIO $ Reduce.reduce auxReduceHandle e
        return $ C.Def x opacity params e'
      C.Foreign {} ->
        return stmt
      C.Expose {} ->
        return stmt
  auxEnv' <- forM auxEnv $ \stmt -> do
    case stmt of
      C.Def x opacity params e -> do
        e' <- liftIO $ Reduce.reduce auxReduceHandle e
        return $ C.Def x opacity params e'
      C.Foreign {} ->
        return stmt
      C.Expose {} ->
        return stmt
  liftIO $ mapM_ (reportTrace h Report.CompPhase "comp") (stmtList'' ++ auxEnv')
  return (stmtList'', auxEnv', defMap)

reportTrace :: Handle -> Report.TracePhase -> T.Text -> C.CompStmt -> IO ()
reportTrace h phase stage stmt = do
  let pathMap = modulePathMap h
  case C.getCompStmtName stmt of
    Nothing ->
      return ()
    Just name -> do
      when (Trace.matches (traceConfig h) pathMap phase name) $ do
        Logger.trace (loggerHandle h) $ "[" <> stage <> "] " <> renderCompStmt stmt

renderCompStmt :: C.CompStmt -> T.Text
renderCompStmt stmt = do
  case stmt of
    C.Def name opacity params body ->
      renderCompDefinition (if isOpaque opacity then "define" else "inline") name params body
    C.Foreign {} ->
      "foreign declaration"
    C.Expose {} ->
      "export declaration"

renderCompDefinition :: T.Text -> DD.DefiniteDescription -> [Ident] -> C.Comp -> T.Text
renderCompDefinition keyword name params body =
  "\n"
    <> keyword
    <> " "
    <> DD.reify name
    <> "("
    <> T.intercalate ", " (map Ident.toText' params)
    <> ") {\n"
    <> C.renderComp 1 body
    <> "\n}"

inlineableTypeDef :: (Stmt, C.CompStmt) -> Maybe C.CompStmt
inlineableTypeDef (sourceStmt, compStmt) = do
  case sourceStmt of
    StmtDefineType {} -> do
      (opacity, _, _) <- C.fromCompStmt compStmt
      if opacity == O.Transparent
        then return compStmt
        else Nothing
    _ ->
      Nothing

clarifyImportedTypeDefList :: Handle -> [Stmt] -> App [C.CompStmt]
clarifyImportedTypeDefList h stmtList = do
  typeDefMap <- liftIO $ TypeDef.get (typeDefHandle h)
  let currentTypeNameList = mapMaybe stmtTypeDefName stmtList
  let typeDefList = filter (not . isCurrentTypeDef currentTypeNameList) $ Map.toList typeDefMap
  stmtList' <- mapM (uncurry $ clarifyImportedTypeDefCached h) typeDefList
  return $ deduplicateCompStmtList $ concat stmtList'

deduplicateCompStmtList :: [C.CompStmt] -> [C.CompStmt]
deduplicateCompStmtList stmtList =
  reverse $ deduplicateCompStmtList' S.empty [] stmtList

deduplicateCompStmtList' :: S.Set DD.DefiniteDescription -> [C.CompStmt] -> [C.CompStmt] -> [C.CompStmt]
deduplicateCompStmtList' nameSet acc stmtList =
  case stmtList of
    [] ->
      acc
    stmt : rest -> do
      case C.getCompStmtName stmt of
        Nothing ->
          deduplicateCompStmtList' nameSet (stmt : acc) rest
        Just name ->
          if S.member name nameSet
            then deduplicateCompStmtList' nameSet acc rest
            else deduplicateCompStmtList' (S.insert name nameSet) (stmt : acc) rest

clarifyImportedTypeDefCached :: Handle -> DD.DefiniteDescription -> TypeDef.TypeDefInfo -> App [C.CompStmt]
clarifyImportedTypeDefCached h name typeDefInfo = do
  stmtList <-
    ImportedTypeDefCache.getOrInsert (importedTypeDefCacheHandle h) name $ do
      reduceOnlyHandle <- liftIO $ newReduceOnlyHandle h
      stmt <- clarifyImportedTypeDef reduceOnlyHandle name typeDefInfo
      auxEnv <- liftIO $ AuxEnv.toCompStmtList <$> AuxEnv.get (auxEnvHandle reduceOnlyHandle)
      return $ stmt : auxEnv
  let compSubstHandle = CompSubst.new (gensymHandle h)
  liftIO $ mapM (CompSubst.refreshStmt compSubstHandle) stmtList

stmtTypeDefName :: Stmt -> Maybe DD.DefiniteDescription
stmtTypeDefName stmt =
  case stmt of
    StmtDefineType _ _ _ name _ _ _ _ _ ->
      Just name
    _ ->
      Nothing

isCurrentTypeDef :: [DD.DefiniteDescription] -> (DD.DefiniteDescription, TypeDef.TypeDefInfo) -> Bool
isCurrentTypeDef currentTypeNameList (name, _) =
  name `elem` currentTypeNameList

clarifyImportedTypeDef :: Handle -> DD.DefiniteDescription -> TypeDef.TypeDefInfo -> App C.CompStmt
clarifyImportedTypeDef h name typeDefInfo = do
  dataInfoOrNone <- liftIO $ Data.lookup (dataHandle h) name
  case dataInfoOrNone of
    Just dataInfo0 -> do
      dataInfo <- liftIO $ refreshDataInfo h dataInfo0
      clarifyDataTypeDef h name (DI.dataParams dataInfo) (DI.consInfoList dataInfo)
    Nothing -> do
      typeDefInfo' <- liftIO $ refreshTypeDefInfo h typeDefInfo
      clarifyAliasTypeDef h name typeDefInfo'

refreshTypeDefInfo :: Handle -> TypeDef.TypeDefInfo -> IO TypeDef.TypeDefInfo
refreshTypeDefInfo h typeDefInfo = do
  (params', sub) <- Subst.refreshTypeBinders (substHandle h) IntMap.empty (TypeDef.typeDefParams typeDefInfo)
  body' <- Subst.substType (substHandle h) sub (TypeDef.typeDefBody typeDefInfo)
  return typeDefInfo {TypeDef.typeDefParams = params', TypeDef.typeDefBody = body'}

refreshDataInfo :: Handle -> DI.DataInfo (BinderF TM.Type) -> IO (DI.DataInfo (BinderF TM.Type))
refreshDataInfo h dataInfo = do
  (dataParams', sub) <- Subst.refreshTypeBinders (substHandle h) IntMap.empty (DI.dataParams dataInfo)
  consInfoList' <- mapM (refreshConsInfo h sub) (DI.consInfoList dataInfo)
  return dataInfo {DI.dataParams = dataParams', DI.consInfoList = consInfoList'}

refreshConsInfo :: Handle -> Subst.TypeSubst -> DI.ConsInfo (BinderF TM.Type) -> IO (DI.ConsInfo (BinderF TM.Type))
refreshConsInfo h sub consInfo = do
  (consImpParams', sub') <- Subst.refreshTypeBinders (substHandle h) sub (DI.consImpParams consInfo)
  consParams' <- Subst.refreshTermBinders (substHandle h) sub' (DI.consParams consInfo)
  return consInfo {DI.consImpParams = consImpParams', DI.consParams = consParams'}

clarifyAliasTypeDef :: Handle -> DD.DefiniteDescription -> TypeDef.TypeDefInfo -> App C.CompStmt
clarifyAliasTypeDef h name typeDefInfo = do
  let params = TypeDef.typeDefParams typeDefInfo
  let body = TypeDef.typeDefBody typeDefInfo
  let context = newContext name
  params' <- dropFst <$> clarifyBinder h context params
  envParam <- liftIO $ makeEnvParam h
  switchParam <- liftIO $ makeSwitchParam h
  let params'' = params' ++ [envParam, switchParam]
  body' <- clarifyStmtDefineTypeBody h (extendContext params context) params'' body
  return $ C.Def name O.Transparent (map fst params'') body'

data MainHandle = MainHandle
  { mainSigmaHandle :: Sigma.Handle,
    mainGensymHandle :: Gensym.Handle
  }

newMain :: Gensym.Handle -> DS.DataSize -> IO MainHandle
newMain gensymHandle dataSize = do
  auxEnvHandle <- AuxEnv.new
  let compSubstHandle = CompSubst.new gensymHandle
  let utilityHandle = Utility.new gensymHandle compSubstHandle auxEnvHandle
  let linearizeHandle = Linearize.new gensymHandle utilityHandle
  let mainSigmaHandle = Sigma.new gensymHandle linearizeHandle utilityHandle dataSize
  let mainGensymHandle = gensymHandle
  return $ MainHandle {..}

clarifyEntryPoint :: MainHandle -> IO ([C.CompStmt], C.DefMap)
clarifyEntryPoint h = do
  baseAuxEnv <- makeBaseAuxEnv (mainSigmaHandle h)
  let defMap = C.toDefMap baseAuxEnv
  let compSubstHandle = CompSubst.new (mainGensymHandle h)
  let reduceHandle = Reduce.new compSubstHandle defMap
  stmtList <- forM baseAuxEnv $ \stmt -> do
    case stmt of
      C.Def x opacity params e -> do
        e' <- Reduce.reduce reduceHandle e
        return $ C.Def x opacity params e'
      C.Foreign {} ->
        return stmt
      C.Expose {} ->
        return stmt
  return (stmtList, defMap)

makeBaseAuxEnv :: Sigma.Handle -> IO [C.CompStmt]
makeBaseAuxEnv sigmaHandle = do
  immediateMux <- Sigma.makeImmediateMux sigmaHandle
  closureMux <- Sigma.makeClosureMux sigmaHandle
  return [immediateMux, closureMux]

clarifyStmt :: Handle -> Stmt -> App C.CompStmt
clarifyStmt h stmt =
  case stmt of
    StmtDefineTerm _ isDestinationPassing _ stmtKind _ f impParams expParams defaultParams codType e -> do
      let context = newContext f
      registerDefaultFunctions h context f [] impParams expParams defaultParams
      liftIO $ registerDefaultEnvType h f (impParams ++ expParams) defaultParams
      let xts = impParams ++ expParams ++ map fst defaultParams
      xts' <- dropFst <$> clarifyBinder h context xts
      let sourceFlags = getSourceFlags xts
      envParam <- liftIO $ makeEnvParam h
      switchParam <- liftIO $ makeSwitchParam h
      let xts'' = xts' ++ [envParam, switchParam]
      let context' = extendContext xts context
      let opacity = SK.toLowOpacityTerm stmtKind
      e' <- clarifyTerm h context' e
      (destParam, e'') <-
        if isDestinationPassing
          then do
            codType' <- clarifyType h context' codType
            liftIO $ toDestinationPassing h codType' e'
          else return (Nothing, e')
      liftIO $ defineWithSourceEntries h f opacity destParam sourceFlags xts' (map Linearize.owned xts'') [fst envParam, fst switchParam] id e''
    StmtDefineType _ stmtKind (SavedHint _) f impParams expParams defaultParams _ body -> do
      let context = newContext f
      registerDefaultFunctions h context f [] impParams expParams defaultParams
      liftIO $ registerDefaultEnvType h f (impParams ++ expParams) defaultParams
      let xts = impParams ++ expParams ++ map fst defaultParams
      case stmtKind of
        SK.Data name dataParams consInfoList -> do
          let consInfoList' = map snd consInfoList
          clarifyDataTypeDef h name dataParams consInfoList'
        _ -> do
          xts' <- dropFst <$> clarifyBinder h context xts
          envParam <- liftIO $ makeEnvParam h
          switchParam <- liftIO $ makeSwitchParam h
          let xts'' = xts' ++ [envParam, switchParam]
          let context' = extendContext xts context
          body' <- clarifyStmtDefineTypeBody h context' xts'' body
          return $ C.Def f (SK.toLowOpacityType stmtKind) (map fst xts'') body'
    StmtDefineResource (SavedHint m) _ dd resourceID _ discarder copier resourceSize -> do
      let liftedName = DD.makeResourceName dd resourceID
      let context = newContext liftedName
      selector <- liftIO $ Gensym.newIdentFromText (gensymHandle h) "selector"
      arg <- liftIO $ Gensym.newIdentFromText (gensymHandle h) "arg"
      extra <- liftIO $ Gensym.newIdentFromText (gensymHandle h) "extra"
      size <- clarifyResourceSize resourceSize
      let resourceArgs = [m :< TM.Var arg, m :< TM.Var extra]
      discard <- clarifyTerm h context (m :< TM.PiElim noTrace CC.normal discarder [] resourceArgs [])
      copy <- clarifyTerm h context (m :< TM.PiElim noTrace CC.normal copier [] resourceArgs [])
      let muxSpec = Utility.MuxSpec {selector, arg, extra, discard, copy, size, defaultValues = []}
      liftIO $ Utility.registerMux (utilityHandle h) O.Transparent liftedName muxSpec
      return $ C.Def dd O.Transparent [] (C.UpIntro $ C.VarGlobal liftedName Arity.muxArity)
    StmtTrope {} -> do
      return $ C.Foreign [] -- nop
    StmtRule {} -> do
      return $ C.Foreign [] -- nop
    StmtForeign foreignList ->
      return $ C.Foreign foreignList
    StmtExpose exportList ->
      return $ C.Expose $ map (\(_, dd, extName, signature) -> (dd, extName, signature)) exportList
    StmtNamespace {} -> do
      return $ C.Foreign [] -- nop

getSourceFlags :: [BinderF TM.Type] -> [Bool]
getSourceFlags =
  map $ VK.isSource . getBinderKind

defineWithSourceEntries ::
  Handle ->
  DD.DefiniteDescription ->
  O.Opacity ->
  Maybe Ident ->
  [Bool] ->
  [(Ident, C.Comp)] ->
  [Linearize.Binder] ->
  [Ident] ->
  (C.Comp -> C.Comp) ->
  C.Comp ->
  IO C.CompStmt
defineWithSourceEntries h f opacity destParam sourceFlags params linearBinders suffixParams wrapEntryBody body = do
  (entryParams, claimBindings) <- newEntryLayout h sourceFlags params
  let borrowedBinders = map (\binder -> binder {Linearize.binderOwnership = Linearize.Borrowed}) linearBinders
  claimBindings' <- mapM (traverse (Linearize.linearizeUser (linearizeHandle h) borrowedBinders)) claimBindings
  body' <- Linearize.linearizeUser (linearizeHandle h) linearBinders body
  let entryParamList = maybeToList destParam ++ entryParams ++ suffixParams
  return $ C.Def f opacity entryParamList (wrapEntryBody (Utility.bindLet claimBindings' body'))

newEntryLayout ::
  Handle ->
  [Bool] ->
  [(Ident, C.Comp)] ->
  IO ([Ident], [(Ident, C.Comp)])
newEntryLayout h sourceFlags params = do
  entries <- forM (zip sourceFlags params) $ \(isSource, (x, t')) ->
    if isSource
      then do
        sourceName <- Gensym.newIdentFromText (gensymHandle h) (Ident.toText x <> "-source")
        sizeComp <- getSizeComp h t'
        claim <- claimSource h sizeComp sourceName
        return (sourceName, [(x, claim)])
      else return (x, [])
  let (entryParams, claimBindings) = unzip entries
  return (entryParams, concat claimBindings)

claimSource :: Handle -> C.Comp -> Ident -> IO C.Comp
claimSource h sizeComp sourceName = do
  (sizeName, sizeVar) <- Gensym.createVar (gensymHandle h) "size"
  (cellName, cellVar) <- Gensym.createVar (gensymHandle h) "cell"
  ignored <- Gensym.newIdentFromText (gensymHandle h) "_"
  return $
    C.UpElim sizeName sizeComp $
      C.UpElim cellName (C.Primitive $ C.Alloc sizeVar) $
        C.UpElim ignored (C.Primitive $ C.Memcpy cellVar (C.VarLocal sourceName) sizeVar) $
          C.UpIntro cellVar

makeEnvParam :: Handle -> IO (Ident, C.Comp)
makeEnvParam h = do
  x <- Gensym.newIdentFromText (gensymHandle h) "env"
  return (x, Sigma.returnImmediateMux) -- top-level function's env is always null

makeSwitchParam :: Handle -> IO (Ident, C.Comp)
makeSwitchParam h = do
  x <- Gensym.newIdentFromText (gensymHandle h) "sw"
  return (x, Sigma.returnImmediateMux)

getSizeComp :: Handle -> C.Comp -> IO C.Comp
getSizeComp h codType = do
  (typeName, typeVar) <- Gensym.createVar (gensymHandle h) "type"
  let sizeQuery = C.PiElimDownElim True typeVar [Selector.selectorValue Selector.sizeSelector, C.null, C.null]
  return $ C.UpElim typeName codType sizeQuery

toDestinationPassing :: Handle -> C.Comp -> C.Comp -> IO (Maybe Ident, C.Comp)
toDestinationPassing h codType e = do
  dest <- Gensym.newIdentFromText (gensymHandle h) "dest"
  sizeComp <- getSizeComp h codType
  return (Just dest, C.DestinationReturn (C.VarLocal dest) sizeComp e)

hasDefaultParams :: Handle -> DD.DefiniteDescription -> IO Bool
hasDefaultParams h name = do
  mType <- Type.lookup (typeHandle h) name
  return $ case mType of
    Just (_ :< WT.Pi _ _ _ _ defaultParams _) ->
      not (null defaultParams)
    Just (_ :< WT.BoxNoema (_ :< WT.Pi _ _ _ _ defaultParams _)) ->
      not (null defaultParams)
    _ ->
      False

envTypeForGlobal :: Handle -> DD.DefiniteDescription -> IO C.Value
envTypeForGlobal h name = do
  useImmediate <- not <$> hasDefaultParams h name
  return $
    if useImmediate
      then Sigma.immediateMux
      else C.VarGlobal (DD.getDefaultEnvDD name) Arity.muxArity

getGlobalArity :: AttrVG.Attr -> Arity.Arity
getGlobalArity AttrVG.Attr {arity, isDestinationPassing} = do
  let extraArity = if isDestinationPassing then 3 else 2
  Arity.add arity (Arity.fromInt extraArity)

defaultLabelName :: DD.DefiniteDescription -> Int -> DD.DefiniteDescription
defaultLabelName dd index =
  DD.appendText dd $ "#default" <> T.pack (show index)

defaultLabelValues :: DD.DefiniteDescription -> [BinderF TM.Type] -> [(BinderF TM.Type, TM.Term)] -> [C.Value]
defaultLabelValues name fixedParams defaultParams =
  zipWith (\index _ -> C.VarGlobal (defaultLabelName name index) (Arity.fromInt (length fixedParams + index + 2))) [0 ..] defaultParams

registerDefaultEnvType :: Handle -> DD.DefiniteDescription -> [BinderF TM.Type] -> [(BinderF TM.Type, TM.Term)] -> IO ()
registerDefaultEnvType h name fixedParams defaultParams = do
  let defaultValues = defaultLabelValues name fixedParams defaultParams
  unless (null defaultValues) $ do
    let envTypeName = DD.getDefaultEnvDD name
    isAlreadyRegistered <- AuxEnv.checkIfAlreadyRegistered (auxEnvHandle h) envTypeName
    unless isAlreadyRegistered $ do
      selector <- Gensym.newIdentFromText (gensymHandle h) "selector"
      (arg, argVar) <- Gensym.createVar (gensymHandle h) "arg"
      extra <- Gensym.newIdentFromText (gensymHandle h) "extra"
      let discard = C.UpIntro C.null
      let copy = C.UpIntro argVar
      let size = Utility.returnIntComp Selector.directSize
      let muxSpec = Utility.MuxSpec {selector, arg, extra, discard, copy, size, defaultValues}
      Utility.registerMux (utilityHandle h) O.Transparent envTypeName muxSpec

registerDefaultFunctions ::
  Handle ->
  Context ->
  DD.DefiniteDescription ->
  [BinderF TM.Type] ->
  [BinderF TM.Type] ->
  [BinderF TM.Type] ->
  [(BinderF TM.Type, TM.Term)] ->
  App ()
registerDefaultFunctions h context name fvs impParams expParams defaultParams =
  case defaultParams of
    [] ->
      return ()
    _ -> do
      fvsAndFixedParams <- dropFst <$> clarifyBinder h context (fvs ++ impParams ++ expParams)
      let fvs' = take (length fvs) fvsAndFixedParams
      let fixedParams = drop (length fvs) fvsAndFixedParams
      let context' = extendContext (fvs ++ impParams ++ expParams) context
      envLayout <- closureEnvLayout h fvs
      registerDefaultFunctions' h context' name envLayout fvs' fixedParams 0 defaultParams

registerDefaultFunctions' ::
  Handle ->
  Context ->
  DD.DefiniteDescription ->
  CL.CellLayout ->
  [(Ident, C.Comp)] ->
  [(Ident, C.Comp)] ->
  Int ->
  [(BinderF TM.Type, TM.Term)] ->
  App ()
registerDefaultFunctions' h context name envLayout fvs params index defaultParams =
  case defaultParams of
    [] ->
      return ()
    (binder@(_, _, x, codType), value) : rest -> do
      let labelName = defaultLabelName name index
      let labelContext = setCurrentFunction labelName context
      codType' <- clarifyType h labelContext codType
      isAlreadyRegistered <- liftIO $ AuxEnv.checkIfAlreadyRegistered (auxEnvHandle h) labelName
      unless isAlreadyRegistered $ do
        body <- clarifyTerm h labelContext value
        let borrowedParams = map (\param -> ClosureParam {paramBinder = Linearize.borrowed param, paramIsSource = False}) params
        liftIO $ registerClosure h labelName O.Opaque Nothing borrowedParams envLayout fvs body
      let context' = extendContext [binder] context
      let params' = params ++ [(x, codType')]
      registerDefaultFunctions' h context' name envLayout fvs params' (index + 1) rest

clarifyBinderBody ::
  Handle ->
  Context ->
  [BinderF TM.Type] ->
  TM.Term ->
  App ([(Ident, C.Comp)], C.Comp)
clarifyBinderBody h context xts e =
  case xts of
    [] -> do
      e' <- clarifyTerm h context e
      return ([], e')
    (m, k, x, t) : rest -> do
      t' <- clarifyType h context t
      (binder, e') <- clarifyBinderBody h (extendContext [(m, k, x, t)] context) rest e
      return ((x, t') : binder, e')

clarifyStmtDefineTypeBody ::
  Handle ->
  Context ->
  [(Ident, C.Comp)] ->
  TM.Type ->
  App C.Comp
clarifyStmtDefineTypeBody h context xts t = do
  clarifyType h context t
    >>= liftIO . Linearize.linearize (linearizeHandle h) (map Linearize.owned xts)

clarifyStmtDefineBody' ::
  Handle ->
  DD.DefiniteDescription ->
  [(Ident, C.Comp)] ->
  C.Comp ->
  App C.CompStmt
clarifyStmtDefineBody' h name xts' dataType = do
  dataType' <- liftIO $ Linearize.linearize (linearizeHandle h) (map Linearize.owned xts') dataType
  return $ C.Def name O.Transparent (map fst xts') dataType'

clarifyTerm :: Handle -> Context -> TM.Term -> App C.Comp
clarifyTerm h context term =
  case term of
    _ :< TM.Var x
      | Just shape <- IntMap.lookup (Ident.toInt x) (localClosures context) ->
          return $ closureOf h shape
      | otherwise ->
          return $ C.UpIntro $ C.VarLocal x
    _ :< TM.VarGlobal (AttrVG.Attr {..}) x -> do
      envType <- liftIO $ envTypeForGlobal h x
      let globalArity = getGlobalArity AttrVG.Attr {..}
      return $
        C.UpIntro $
          C.SigmaIntro
            (DI.closureLayout (dataSize h))
            [ envType,
              C.null,
              C.VarGlobal x globalArity
            ]
    _ :< TM.PiIntro (AttrL.Attr {name, isDestinationPassing, codType}) impParams expParams defaultParams e -> do
      let destCodType = if isDestinationPassing then Just codType else Nothing
      clarifyClosure h context name destCodType (TM.chainOf (chainEnv context) [term]) impParams expParams defaultParams e
    _ :< TM.PiElim _ conv e impArgs expArgs defaultArgs -> do
      conv' <- CC.traverseTypes (clarifyType h context) conv
      impArgs' <- mapM (clarifyTypePlus h context) impArgs
      let allConventions = CC.argumentsFor (length expArgs + length defaultArgs) conv'
      let (expConventions, defaultConventions) = splitAt (length expArgs) allConventions
      expArgs' <- mapM (clarifyPlus h context) expArgs
      defaultArgs' <- mapM (traverse (clarifyPlus h context)) defaultArgs
      let allArgs = impArgs' ++ expArgs' ++ catMaybes defaultArgs'
      case e of
        _ :< TM.Prim (PV.Op op) ->
          return $ callPrimOp op allArgs
        _ -> do
          e' <- clarifyTerm h context e
          let expArgsWithPassings = zip expConventions expArgs'
          let defaultArgsWithPassings = zip defaultConventions defaultArgs'
          liftIO $ callClosure h conv' e' impArgs' expArgsWithPassings defaultArgsWithPassings
    m :< TM.DataIntro (AttrDI.Attr {..}) consName dataArgs consImpArgs consArgs -> do
      od <- liftIO $ OptimizableData.lookup (optDataHandle h) consName
      case od of
        Just OD.Enum ->
          return $ C.UpIntro $ C.Int slotIntSize (D.reify discriminant)
        Just OD.Unary
          | [e] <- consArgs ->
              clarifyTerm h context e
          | otherwise ->
              raiseCritical m "Found a malformed unary data in Scene.Clarify.clarifyTerm"
        _ -> do
          (zs1, es1, xs1) <- unzip3 <$> mapM (clarifyTypePlus h context) (dataArgs ++ consImpArgs)
          (zs2, es2, xs2) <- unzip3 <$> mapM (clarifyPlus h context) consArgs
          dataInfo <- Data.lookupOrCritical (dataHandle h) m dataName
          consInfo <- getConsInfoByDiscriminant h m discriminant (DI.consInfoList dataInfo)
          let shape = DI.cellShape (dataSize h) dataInfo
          let layout = DI.consLayout shape consInfo
          let fieldStorageList = DI.consParamLayouts consInfo
          when (length fieldStorageList /= length xs2) $
            raiseCritical m "Found a constructor layout arity mismatch"
          let headerEntries = discriminantEntries shape discriminant
          let typeArgEntries = map (DI.dataArgStorage,) xs1
          let entries = headerEntries ++ typeArgEntries ++ zip fieldStorageList xs2
          packedBody <- liftIO $ Sigma.introCell (sigmaHandle h) layout entries
          return $
            Utility.bindLet (zip zs1 es1 ++ zip zs2 es2) packedBody
    m :< TM.DataElim _ isNoetic xets tree -> do
      let (xs, es, _) = unzip3 xets
      let mxts = map (\x -> (m, VK.normal, x, m :< TM.Tau)) xs
      es' <- mapM (clarifyTerm h context) es
      (tree', _) <- clarifyDecisionTree h (extendContext mxts context) isNoetic IntMap.empty IntMap.empty tree
      liftIO $ Utility.bindShared (utilityHandle h) (zip xs es') tree'
    _ :< TM.BoxIntro _ letSeq e -> do
      embody h context letSeq e
    _ :< TM.BoxIntroLift _ e -> do
      clarifyTerm h context e
    _ :< TM.EmbedIntro e -> do
      C.UpIntro <$> clarifyStaticValue h context e
    _ :< TM.BoxElim {} ->
      clarifyLetChainTerm h context term
    _ :< TM.CodeIntro _ e -> do
      clarifyClosure h context Nothing Nothing (TM.chainOf (chainEnv context) [term]) [] [] [] e
    m :< TM.CodeElim traceID e -> do
      clarifyTerm h context $ m :< TM.PiElim traceID CC.normal e [] [] []
    _ :< TM.TauIntro ty -> do
      clarifyType h context ty
    _ :< TM.TauElim {} ->
      clarifyLetChainTerm h context term
    _ :< TM.Let {} ->
      clarifyLetChainTerm h context term
    m :< TM.LetRec _ attr mxt impParams expParams defaultParams e cont -> do
      context' <- liftLetRec h context m attr mxt impParams expParams defaultParams e
      clarifyTerm h context' cont
    _ :< TM.Invoke _ body -> do
      clarifyTerm h context body
    m :< TM.Prim primValue ->
      case primValue of
        PV.Int _ size l ->
          return $ C.UpIntro (C.Int size l)
        PV.Float _ size l ->
          return $ C.UpIntro (C.Float size l)
        PV.Op op -> do
          clarifyPrimOp h context op m
        PV.NoeticString _ text ->
          return $ C.UpIntro $ C.VarStaticBytes $ TE.encodeUtf8 text
        PV.NoeticBinary _ bytes ->
          return $ C.UpIntro $ C.VarStaticBytes bytes
        PV.Text text ->
          return $ C.UpIntro $ C.VarStaticBytes $ TE.encodeUtf8 text
        PV.Blob bytes ->
          return $ C.UpIntro $ C.VarStaticBytes bytes
        PV.Rune r -> do
          let t = fromPrimNum m (PT.Int PNS.IntSize32)
          clarifyTerm h context $ m :< TM.Prim (PV.Int t PNS.IntSize32 (RU.asInt r))
    _ :< TM.Magic _ der -> do
      clarifyMagic h context der

clarifyType :: Handle -> Context -> TM.Type -> App C.Comp
clarifyType h context ty =
  case ty of
    _ :< TM.Tau -> do
      return Sigma.returnImmediateMux
    _ :< TM.TyVar x -> do
      return $ C.UpIntro $ C.VarLocal x
    _ :< TM.TyVarGlobal (AttrVG.Attr {..}) x -> do
      envType <- liftIO $ envTypeForGlobal h x
      let globalArity = getGlobalArity AttrVG.Attr {..}
      return $
        C.UpIntro $
          C.SigmaIntro
            (DI.closureLayout (dataSize h))
            [ envType,
              C.null,
              C.VarGlobal x globalArity
            ]
    _ :< TM.TyApp t args -> do
      t' <- clarifyType h context t
      args' <- mapM (clarifyTypePlus h context) args
      liftIO $ callClosure h CC.normal t' args' [] []
    _ :< TM.Pi {} ->
      return Sigma.returnClosureMux
    m :< TM.Data _ name dataArgs -> do
      od <- liftIO $ OptimizableData.lookup (optDataHandle h) name
      case od of
        Just OD.Enum ->
          return Sigma.returnImmediateMux
        Just OD.Unary -> do
          specializedArgType <- specializeUnaryDataType h m name dataArgs
          clarifyType h context specializedArgType
        _ -> do
          let arity = Arity.fromInt $ length dataArgs + 2
          envType <- liftIO $ envTypeForGlobal h name
          let cls =
                C.UpIntro $
                  C.SigmaIntro
                    (DI.closureLayout (dataSize h))
                    [ envType,
                      C.null,
                      C.VarGlobal name arity
                    ]
          dataArgs' <- mapM (clarifyTypePlus h context) dataArgs
          liftIO $ callClosure h CC.normal cls dataArgs' [] []
    _ :< TM.Box t -> do
      clarifyType h context t
    _ :< TM.BoxNoema {} ->
      return Sigma.returnImmediateMux
    _ :< TM.Embed {} ->
      return Sigma.returnImmediateMux
    _ :< TM.Code {} ->
      return Sigma.returnClosureMux
    _ :< TM.PrimType {} ->
      return Sigma.returnImmediateMux
    _ :< TM.Resource dd resourceID -> do
      return $ C.UpIntro $ C.VarGlobal (DD.makeResourceName dd resourceID) Arity.muxArity
    _ :< TM.Void ->
      return Sigma.returnImmediateMux

embody :: Handle -> Context -> [(BinderF TM.Type, TM.Term)] -> TM.Term -> App C.Comp
embody h context xets cont =
  case xets of
    [] ->
      clarifyTerm h context cont
    (mxt@(_, _, x, t), e) : rest -> do
      t' <- clarifyType h context t
      (valueVarName, value, valueVar) <- clarifyPlus h context e
      copyApp <- liftIO $ toCopyAppWith (utilityHandle h) True valueVar t'
      cont' <- embody h (extendContext [mxt] context) rest cont
      cont'' <- liftIO $ Linearize.linearizeUser (linearizeHandle h) [Linearize.owned (x, t')] cont'
      return $ Utility.bindLet [(valueVarName, value), (x, copyApp)] cont''

data TermBinding = TermBinding
  { termBindingBinder :: BinderF TM.Type,
    termBindingValue :: TM.Term
  }

clarifyLetChainTerm :: Handle -> Context -> TM.Term -> App C.Comp
clarifyLetChainTerm h context term = do
  let (bindings, body) = peelLetChain term
  chain <- clarifyLetChain h context bindings
  body' <- clarifyTerm h (extendContext (map termBindingBinder bindings) context) body
  liftIO $ Linearize.linearizeLetChain (linearizeHandle h) chain body'

peelLetChain :: TM.Term -> ([TermBinding], TM.Term)
peelLetChain term =
  case term of
    _ :< TM.Let mxt e1 e2 ->
      prependBindings [TermBinding mxt e1] e2
    _ :< TM.TauElim _ (mx, _, x) e1 e2 ->
      prependBindings [TermBinding (mx, VK.normal, x, mx :< TM.Tau) e1] e2
    _ :< TM.BoxElim _ castSeq mxt e1 uncastSeq e2 -> do
      let castBindings = map (uncurry TermBinding) castSeq
      let uncastBindings = map (uncurry TermBinding) uncastSeq
      prependBindings (castBindings ++ TermBinding mxt e1 : uncastBindings) e2
    _ ->
      ([], term)

prependBindings :: [TermBinding] -> TM.Term -> ([TermBinding], TM.Term)
prependBindings bindings cont = do
  let (innerBindings, body) = peelLetChain cont
  (bindings ++ innerBindings, body)

clarifyLetChain :: Handle -> Context -> [TermBinding] -> App [Linearize.LetBinding]
clarifyLetChain h context bindings =
  case bindings of
    [] ->
      return []
    TermBinding {termBindingBinder = mxt@(_, _, x, t), termBindingValue} : rest -> do
      e' <- clarifyTerm h context termBindingValue
      t' <- clarifyType h context t
      rest' <- clarifyLetChain h (extendContext [mxt] context) rest
      let binding =
            Linearize.LetBinding
              { Linearize.letBinder = x,
                Linearize.letBinderType = t',
                Linearize.letValue = e'
              }
      return $ binding : rest'

type Size =
  Int

type TypeArgsMap = IntMap.IntMap ([(Ident, TM.Type)], Size)

type InlineFieldMap = IntMap.IntMap CL.Chunks

fieldStoragesOfConsInfo ::
  Handle ->
  Context ->
  DI.ConsInfo (BinderF TM.Type) ->
  App [Sigma.FieldLayout]
fieldStoragesOfConsInfo h context consInfo = do
  forM (zip (DI.consParamLayouts consInfo) (DI.consParams consInfo)) $ \(layout, (_, _, _, t)) -> do
    fieldType <- clarifyType h context t
    return $ Sigma.FieldLayout {Sigma.fieldType = fieldType, Sigma.fieldShape = layout}

clarifyStaticValue :: Handle -> Context -> TM.Term -> App C.Value
clarifyStaticValue h context term =
  case term of
    m :< TM.DataIntro (AttrDI.Attr {..}) consName dataArgs consImpArgs consArgs -> do
      od <- liftIO $ OptimizableData.lookup (optDataHandle h) consName
      case od of
        Just OD.Enum ->
          return $ C.Int slotIntSize (D.reify discriminant)
        Just OD.Unary
          | [e] <- consArgs ->
              clarifyStaticValue h context e
          | otherwise ->
              raiseCritical m "Found a malformed unary data in Clarify.clarifyStaticValue"
        _ -> do
          typeArgSlots <- mapM (staticMux h context) (dataArgs ++ consImpArgs)
          consArgSlots <- mapM (clarifyStaticValue h context) consArgs
          dataInfo <- Data.lookupOrCritical (dataHandle h) m dataName
          consInfo <- getConsInfoByDiscriminant h m discriminant (DI.consInfoList dataInfo)
          let fieldStorageList = DI.consParamLayouts consInfo
          when (length fieldStorageList /= length consArgSlots) $
            raiseCritical m "Found a constructor layout arity mismatch"
          let shape = DI.cellShape (dataSize h) dataInfo
          let headerEntries = discriminantEntries shape discriminant
          let typeArgEntries = map (DI.dataArgStorage,) typeArgSlots
          let fieldEntries = zip fieldStorageList consArgSlots
          staticCell h m (DI.shapeByteSize shape) $ headerEntries ++ typeArgEntries ++ fieldEntries
    m :< TM.PiIntro {} ->
      clarifyStaticClosure h context m term
    m :< TM.Var _ ->
      clarifyStaticClosure h context m term
    m :< TM.LetRec _ attr mxt impParams expParams defaultParams e cont -> do
      context' <- liftLetRec h context m attr mxt impParams expParams defaultParams e
      clarifyStaticValue h context' cont
    m :< TM.CodeIntro {} ->
      clarifyStaticClosure h context m term
    m :< TM.VarGlobal {} ->
      clarifyStaticClosure h context m term
    _ :< TM.BoxIntroLift _ e ->
      clarifyStaticValue h context e
    _ :< TM.EmbedIntro e ->
      clarifyStaticValue h context e
    _ :< TM.Invoke _ e ->
      clarifyStaticValue h context e
    _ :< TM.Magic _ (M.LowMagic (LM.OpaqueValue e)) ->
      clarifyStaticValue h context e
    _ :< TM.TauIntro ty ->
      staticMux h context ty
    m :< TM.Prim primValue ->
      case primValue of
        PV.Int _ size l ->
          return $ C.Int size l
        PV.Float _ size l ->
          return $ C.Float size l
        PV.NoeticString _ text ->
          return $ C.VarStaticBytes $ TE.encodeUtf8 text
        PV.NoeticBinary _ bytes ->
          return $ C.VarStaticBytes bytes
        PV.Text text ->
          return $ C.VarStaticBytes $ TE.encodeUtf8 text
        PV.Blob bytes ->
          return $ C.VarStaticBytes bytes
        PV.Rune r ->
          return $ C.Int PNS.IntSize32 (RU.asInt r)
        PV.Op {} ->
          raiseNonStaticValue m
    m :< _ ->
      raiseNonStaticValue m

clarifyStaticClosure :: Handle -> Context -> Hint -> TM.Term -> App C.Value
clarifyStaticClosure h context m term =
  clarifyTerm h context term >>= staticClosureOf h m

staticClosureOf :: Handle -> Hint -> C.Comp -> App C.Value
staticClosureOf h m closure =
  case closure of
    C.UpIntro (C.SigmaIntro layout slots) -> do
      slots' <- mapM (staticSlotOf m) slots
      label <- liftIO $ newStaticDataLabel h
      return $ C.StaticSigmaIntro label layout slots'
    _ ->
      raiseNonStaticValue m

staticSlotOf :: Hint -> C.Value -> App C.Value
staticSlotOf m v =
  case v of
    C.VarGlobal {} ->
      return v
    C.VarStaticBytes {} ->
      return v
    C.StaticSigmaIntro {} ->
      return v
    C.Int {} ->
      return v
    C.Float {} ->
      return v
    C.SigmaIntro _ [] ->
      return v
    _ ->
      raiseNonStaticValue m

staticCell :: Handle -> Hint -> Int -> [(CL.FieldStorage, C.Value)] -> App C.Value
staticCell h m byteSize entries = do
  let offsets = CL.storageOffsets (dataSize h) 0 (map fst entries)
  (slotsList, valuesList) <- unzip <$> zipWithM (staticEntry m) offsets entries
  label <- liftIO $ newStaticDataLabel h
  let layout = CL.CellLayout {CL.cellSlots = concat slotsList, CL.cellByteSize = byteSize}
  return $ C.StaticSigmaIntro label layout $ concat valuesList

staticEntry :: Hint -> Int -> (CL.FieldStorage, C.Value) -> App ([(Int, CL.FieldWidth)], [C.Value])
staticEntry m offset (storage, value) =
  case storage of
    CL.StoredDirect _ ->
      return (CL.storageSlots offset storage, [value])
    CL.StoredFlat chunks ->
      case value of
        C.StaticSigmaIntro _ inner innerValues
          | CL.cellByteSize inner == sum chunks ->
              return (CL.inlineSlots offset inner, innerValues)
        C.SigmaIntro _ []
          | null chunks ->
              return ([], [])
        _ ->
          raiseCritical m "Found an inlined field of an unexpected static layout"

discriminantEntries :: DI.CellShape -> D.Discriminant -> [(CL.FieldStorage, C.Value)]
discriminantEntries shape discriminant =
  case DI.shapeHeader shape of
    Nothing ->
      []
    Just width ->
      [(CL.StoredDirect width, C.Int slotIntSize (D.reify discriminant))]

staticMux :: Handle -> Context -> TM.Type -> App C.Value
staticMux h context ty =
  case ty of
    _ :< TM.Tau ->
      return Sigma.immediateMux
    _ :< TM.Pi {} ->
      return Sigma.closureMux
    m :< TM.Data _ name dataArgs -> do
      od <- liftIO $ OptimizableData.lookup (optDataHandle h) name
      case od of
        Just OD.Enum ->
          return Sigma.immediateMux
        Just OD.Unary -> do
          specializedArgType <- specializeUnaryDataType h m name dataArgs
          staticMux h context specializedArgType
        _ ->
          return $ C.VarGlobal (DD.getFormDD name) Arity.muxArity
    _ :< TM.Box t ->
      staticMux h context t
    _ :< TM.BoxNoema {} ->
      return Sigma.immediateMux
    _ :< TM.Embed {} ->
      return Sigma.immediateMux
    _ :< TM.Code {} ->
      return Sigma.closureMux
    _ :< TM.PrimType {} ->
      return Sigma.immediateMux
    _ :< TM.Void ->
      return Sigma.immediateMux
    _ :< TM.Resource dd resourceID ->
      return $ C.VarGlobal (DD.makeResourceName dd resourceID) Arity.muxArity
    m :< TM.TyVarGlobal {} ->
      clarifyType h context ty >>= staticClosureOf h m
    _ :< TM.TyApp {} ->
      registerTypeStub h context ty
    m :< TM.TyVar {} ->
      raiseCritical m "Found a type variable inside an embedded value"

registerTypeStub :: Handle -> Context -> TM.Type -> App C.Value
registerTypeStub h context ty = do
  stubID <- liftIO $ freshLocalNameID h (currentFunction context)
  let name = DD.appendText (currentFunction context) ("#type-stub." <> T.pack (show stubID))
  typeValue <- clarifyType h context ty
  (selectorName, selectorVar) <- liftIO $ Gensym.createVar (gensymHandle h) "selector"
  (argName, argVar) <- liftIO $ Gensym.createVar (gensymHandle h) "arg"
  (extraName, extraVar) <- liftIO $ Gensym.createVar (gensymHandle h) "extra"
  (typeName, typeVar) <- liftIO $ Gensym.createVar (gensymHandle h) "type"
  let body = C.UpElim typeName typeValue (C.PiElimDownElim False typeVar [selectorVar, argVar, extraVar])
  liftIO $ AuxEnv.insert (auxEnvHandle h) name (C.Def name O.Opaque [selectorName, argName, extraName] body)
  return $ C.VarGlobal name Arity.muxArity

newStaticDataLabel :: Handle -> IO T.Text
newStaticDataLabel h = do
  i <- Gensym.newCount (gensymHandle h)
  return $ "static;" <> T.pack (show i)

raiseNonStaticValue :: Hint -> App a
raiseNonStaticValue m =
  raiseCritical m "Found a non-static term inside an embedded value"

clarifyDataTypeDef ::
  Handle ->
  DD.DefiniteDescription ->
  [BinderF TM.Type] ->
  [DI.ConsInfo (BinderF TM.Type)] ->
  App C.CompStmt
clarifyDataTypeDef h name dataParams consInfoList = do
  let context = newContext name
  dataParams' <- dropFst <$> clarifyBinder h context dataParams
  envParam <- liftIO $ makeEnvParam h
  switchParam <- liftIO $ makeSwitchParam h
  let xts = dataParams' ++ [envParam, switchParam]
  od <- liftIO $ OptimizableData.lookup (optDataHandle h) name
  case od of
    Just OD.Enum ->
      liftIO (Sigma.returnSigmaEnumMux (sigmaHandle h) name O.Transparent)
        >>= clarifyStmtDefineBody' h name xts
    Just OD.Unary -> do
      case consInfoList of
        [DI.ConsInfo {DI.consParams = [(_, _, _, t)]}] -> do
          clarifyType h (extendContext dataParams context) t
            >>= clarifyStmtDefineBody' h name xts
        _ ->
          raiseCritical' $ DataInfo.brokenUnaryMessage name
    _ -> do
      let shape = DI.cellShapeOf (dataSize h) dataParams consInfoList
      dataInfo' <- mapM (clarifyDataClause h context shape dataParams) consInfoList
      liftIO (Sigma.returnSigmaDataMux (sigmaHandle h) name O.Opaque shape dataInfo')
        >>= clarifyStmtDefineBody' h name xts

getDataCellByteSizeFromType :: Handle -> TM.Type -> App Int
getDataCellByteSizeFromType h t =
  case t of
    m :< TM.Data _ dataName _ -> do
      dataInfo <- Data.lookupOrCritical (dataHandle h) m dataName
      return $ DI.shapeByteSize $ DI.cellShape (dataSize h) dataInfo
    _ :< TM.TyApp t' _ ->
      getDataCellByteSizeFromType h t'
    m :< TM.TyVarGlobal _ dataName -> do
      dataInfo <- Data.lookupOrCritical (dataHandle h) m dataName
      return $ DI.shapeByteSize $ DI.cellShape (dataSize h) dataInfo
    m :< _ ->
      raiseCritical m "Kernel.Clarify.Clarify.getDataCellByteSizeFromType"

clarifyDataClause ::
  Handle ->
  Context ->
  DI.CellShape ->
  [BinderF TM.Type] ->
  DI.ConsInfo (BinderF TM.Type) ->
  App Sigma.DataConstructorInfo
clarifyDataClause h context shape dataParamsVal consInfo = do
  let typeParams = dataParamsVal ++ DI.consImpParams consInfo
  typeParams' <- dropFst <$> clarifyBinder h context typeParams
  let context' = extendContext typeParams context
  fieldStorages <- fieldStoragesOfConsInfo h context' consInfo
  let consParams' = zip (map getBinderIdent (DI.consParams consInfo)) fieldStorages
  return $
    Sigma.DataConstructorInfo
      { Sigma.discriminant = DI.discriminant consInfo,
        Sigma.typeParams = typeParams',
        Sigma.consParams = consParams',
        Sigma.cellLayout = DI.consLayout shape consInfo
      }

clarifyDecisionTree ::
  Handle ->
  Context ->
  N.IsNoetic ->
  TypeArgsMap ->
  InlineFieldMap ->
  DT.DecisionTree TM.Type TM.Term ->
  App (C.Comp, [BinderF TM.Type])
clarifyDecisionTree h context isNoetic typeArgsMap inlineFieldMap tree =
  case tree of
    DT.Leaf consumedCursorList leaf@(m :< _) -> do
      let chain = TM.chainOfDecisionTree (chainEnv context) m tree
      cont' <- clarifyTerm h context leaf
      (cont'', dataChain) <- tidyCursorList h context isNoetic typeArgsMap inlineFieldMap consumedCursorList cont'
      if isNoetic
        then return (cont'', chain)
        else do
          let usedInlineFields = mapMaybe (\x -> (x,) <$> IntMap.lookup (Ident.toInt x) inlineFieldMap) $ S.toList $ freeVars leaf
          cont''' <- liftIO $ foldM (\e (x, chunks) -> Sigma.materializeInlineField (sigmaHandle h) x chunks e) cont'' usedInlineFields
          return (cont''', dataChain ++ chain)
    DT.Unreachable -> do
      return (C.Unreachable, [])
    DT.Switch (cursor, cursorType@(m :< _)) (fallbackClause, clauseList) -> do
      (fallbackClause', fallbackChain) <- clarifyDecisionTree h context isNoetic typeArgsMap inlineFieldMap fallbackClause
      tmp <- mapM (clarifyCase h context isNoetic typeArgsMap inlineFieldMap cursor cursorType) clauseList
      let (enumCaseList, clauseList', clauseChainList) = unzip3 tmp
      let branchChain = nubFreeVariables $ fallbackChain ++ concat clauseChainList
      let chain = castTypeArgsToNoema typeArgsMap $ filter (\(_, _, x, _) -> x /= cursor) branchChain
      let aligner = alignFreeVariable h context chain
      fallbackClause'' <- aligner fallbackClause'
      clauseList'' <- mapM aligner clauseList'
      let newChain = (m, VK.normal, cursor, m :< TM.Tau) : chain
      let idents = nubOrd $ map getBinderIdent newChain
      let enumClauses = zip enumCaseList clauseList''
      ck <- getClauseDataGroup h cursorType
      case ck of
        Just OD.Enum -> do
          tree' <-
            liftIO $ Utility.getEnumElim (utilityHandle h) idents (C.VarLocal cursor) fallbackClause'' enumClauses
          return (tree', newChain)
        Just OD.Unary -> do
          return (getFirstClause fallbackClause'' clauseList'', newChain)
        _ -> do
          (_, dataInfo) <- lookupDataEntryFromTypeOrCritical h m cursorType
          let shape = DI.cellShape (dataSize h) dataInfo
          case DI.shapeHeader shape of
            Nothing ->
              return (getFirstClause fallbackClause'' clauseList'', newChain)
            Just _ -> do
              (disc, discVar) <- liftIO $ Gensym.createVar (gensymHandle h) "disc"
              enumElim <-
                liftIO $ Utility.getEnumElim (utilityHandle h) idents discVar fallbackClause'' enumClauses
              let loadDiscriminant =
                    C.Primitive (C.Magic (LM.Load (DI.discriminantLoadType shape) (C.VarLocal cursor)))
              return (C.UpElim disc loadDiscriminant enumElim, newChain)
    DT.Select tag@(_, _, tagVar, _) selector cont -> do
      (selector', selectorChain) <- clarifyDecisionTree h context True typeArgsMap inlineFieldMap selector
      (cont', contChain) <- clarifyDecisionTree h (extendContext [tag] context) isNoetic typeArgsMap inlineFieldMap cont
      let contChain' = filter (\(_, _, x, _) -> x /= tagVar) contChain
      return (C.UpElim tagVar selector' cont', selectorChain ++ contChain')

getFirstClause :: C.Comp -> [C.Comp] -> C.Comp
getFirstClause fallbackClause clauseList =
  case clauseList of
    [] ->
      fallbackClause
    clause : _ ->
      clause

getClauseDataGroup :: Handle -> TM.Type -> App (Maybe OD.OptimizableData)
getClauseDataGroup h term =
  case term of
    _ :< TM.Data _ dataName _ -> do
      liftIO $ OptimizableData.lookup (optDataHandle h) dataName
    _ :< TM.TyApp t _ -> do
      getClauseDataGroup h t
    _ :< TM.TyVarGlobal _ dataName -> do
      liftIO $ OptimizableData.lookup (optDataHandle h) dataName
    _ :< TM.PrimType (PT.Int _) -> do
      return $ Just OD.Enum
    _ :< TM.PrimType PT.Rune -> do
      return $ Just OD.Enum
    _ ->
      raiseCritical' "Kernel.Clarify.Clarify.getClauseDataGroup"

getConsInfoByDiscriminant ::
  Handle ->
  Hint ->
  D.Discriminant ->
  [DI.ConsInfo (BinderF TM.Type)] ->
  App (DI.ConsInfo (BinderF TM.Type))
getConsInfoByDiscriminant h m discriminant consInfoList = do
  case consInfoList of
    [] ->
      raiseCritical m "Could not find constructor metadata by discriminant"
    consInfo : rest -> do
      if DI.discriminant consInfo == discriminant
        then return consInfo
        else getConsInfoByDiscriminant h m discriminant rest

lookupDataEntryFromTypeOrCritical ::
  Handle ->
  Hint ->
  TM.Type ->
  App (DD.DefiniteDescription, DI.DataInfo (BinderF TM.Type))
lookupDataEntryFromTypeOrCritical h m t =
  case t of
    _ :< TM.Data _ dataName _ -> do
      dataInfo <- Data.lookupOrCritical (dataHandle h) m dataName
      return (dataName, dataInfo)
    _ :< TM.TyApp t' _ ->
      lookupDataEntryFromTypeOrCritical h m t'
    _ :< TM.TyVarGlobal _ dataName -> do
      dataInfo <- Data.lookupOrCritical (dataHandle h) m dataName
      return (dataName, dataInfo)
    _ ->
      raiseCritical m "Could not find data metadata from case cursor type"

specializeUnaryDataType ::
  Handle ->
  Hint ->
  DD.DefiniteDescription ->
  [TM.Type] ->
  App TM.Type
specializeUnaryDataType h m dataName dataArgs = do
  dataInfo <- Data.lookupOrCritical (dataHandle h) m dataName
  DataInfo.specializeUnary (substHandle h) m dataName dataInfo dataArgs

castTypeArgsToNoema :: TypeArgsMap -> [BinderF TM.Type] -> [BinderF TM.Type]
castTypeArgsToNoema typeArgsMap chain = do
  let typeArgVars = S.fromList $ concatMap (map fst . fst) $ IntMap.elems typeArgsMap
  flip map chain $ \binder@(m, k, x, t) ->
    if S.member x typeArgVars
      then (m, k, x, m :< TM.BoxNoema t)
      else binder

tidyCursorList ::
  Handle ->
  Context ->
  N.IsNoetic ->
  TypeArgsMap ->
  InlineFieldMap ->
  [Ident] ->
  C.Comp ->
  App (C.Comp, [BinderF TM.Type])
tidyCursorList h context isNoetic typeArgsMap inlineFieldMap consumedCursorList cont =
  case consumedCursorList of
    [] ->
      return (cont, [])
    cursor : rest -> do
      case IntMap.lookup (Ident.toInt cursor) typeArgsMap of
        Nothing ->
          error "tidyCursor"
        Just (typeArgs, cursorSize) -> do
          let (typeArgVars, typeArgTypes) = unzip typeArgs
          typeArgTypes' <- mapM (clarifyType h context) typeArgTypes
          (cont', chain) <- tidyCursorList h context isNoetic typeArgsMap inlineFieldMap rest cont
          let freeCursor =
                if isNoetic || IntMap.member (Ident.toInt cursor) inlineFieldMap
                  then cont'
                  else C.Free (C.VarLocal cursor) (Just cursorSize) cont'
          let toBinder = if isNoetic then Linearize.borrowed else Linearize.owned
          tmp <- liftIO $ Linearize.linearizeUser (linearizeHandle h) (map toBinder $ zip typeArgVars typeArgTypes') freeCursor
          let newChain = zipWith (\x t@(m :< _) -> (m, VK.normal, x, t)) typeArgVars typeArgTypes
          return (tmp, newChain ++ chain)

clarifyCase ::
  Handle ->
  Context ->
  N.IsNoetic ->
  TypeArgsMap ->
  InlineFieldMap ->
  Ident ->
  TM.Type ->
  DT.Case TM.Type TM.Term ->
  App (EC.EnumCase, C.Comp, [BinderF TM.Type])
clarifyCase h context isNoetic typeArgsMap inlineFieldMap cursor cursorType decisionCase = do
  case decisionCase of
    DT.LiteralCase _ l cont -> do
      (body', contChain) <- clarifyDecisionTree h context isNoetic typeArgsMap inlineFieldMap cont
      return (EC.Int (L.asInt l), body', contChain)
    DT.ConsCase (DT.ConsCaseRecord {..}) -> do
      let (_, dataTypes) = unzip dataArgs
      dataArgVars <- liftIO $ mapM (const $ Gensym.newIdentFromText (gensymHandle h) "dataArg") dataTypes
      let consImpVars = map getBinderIdent consImpBinders
      let typeArgEntries = zip dataArgVars dataTypes ++ map (\(_, _, x, t) -> (x, t)) consImpBinders
      let typeArgVars = dataArgVars ++ consImpVars
      cursorSize <- getDataCellByteSizeFromType h cursorType
      let typeArgsMap' = IntMap.insert (Ident.toInt cursor) (typeArgEntries, cursorSize) typeArgsMap
      let consBinders' = map (\(m, k, x, _) -> (m, k, x, m :< TM.Tau)) consBinders
      let prefixChain = TM.chainOfCaseWithoutCont (chainEnv context) decisionCase
      let contContext = extendContext (consImpBinders ++ consBinders') context
      let consArgVars = map getBinderIdent consBinders
      let argVars = typeArgVars ++ consArgVars
      let clarifyCont inlineFieldMap' = do
            (body', contChain) <- clarifyDecisionTree h contContext isNoetic typeArgsMap' inlineFieldMap' cont
            let contChain' = filter (\(_, _, x, _) -> x `notElem` argVars) contChain
            return (body', prefixChain ++ contChain')
      od <- liftIO $ OptimizableData.lookup (optDataHandle h) consDD
      case od of
        Just OD.Enum -> do
          (body', chain) <- clarifyCont inlineFieldMap
          return (EC.Int (D.reify disc), body', chain)
        Just OD.Unary
          | [(_, _, consBinder, _)] <- consBinders -> do
              let inlineFieldMap' =
                    case IntMap.lookup (Ident.toInt cursor) inlineFieldMap of
                      Just chunks ->
                        IntMap.insert (Ident.toInt consBinder) chunks inlineFieldMap
                      Nothing ->
                        inlineFieldMap
              (body', chain) <- clarifyCont inlineFieldMap'
              return
                ( EC.Int 0,
                  C.UpElim consBinder (C.UpIntro (C.VarLocal cursor)) body',
                  chain
                )
          | otherwise ->
              raiseCritical' "Found a non-unary consArgs for unary ADT"
        _ -> do
          (_, dataInfo) <- lookupDataEntryFromTypeOrCritical h mCons cursorType
          layoutConsInfo <- getConsInfoByDiscriminant h mCons disc (DI.consInfoList dataInfo)
          when (length (DI.consParams layoutConsInfo) /= length consBinders) $
            raiseCritical mCons "Found a constructor layout arity mismatch"
          let fieldStorageList = DI.consParamLayouts layoutConsInfo
          let shape = DI.cellShape (dataSize h) dataInfo
          let layout = DI.consLayout shape layoutConsInfo
          let fieldEntries = zip consArgVars fieldStorageList
          let inlineFields = [(Ident.toInt x, chunks) | (x, CL.StoredFlat chunks) <- fieldEntries]
          (body', chain) <- clarifyCont $ IntMap.union (IntMap.fromList inlineFields) inlineFieldMap
          let cursorVar = C.VarLocal cursor
          headerVars <-
            case DI.shapeHeader shape of
              Nothing ->
                return []
              Just _ -> do
                discriminantVar <- liftIO $ Gensym.newIdentFromText (gensymHandle h) "discriminant"
                return [discriminantVar]
          let prefixVars = headerVars ++ typeArgVars
          bindFields <-
            liftIO $
              Sigma.bindFieldsInPlace (sigmaHandle h) cursorVar layout (length prefixVars) fieldEntries body'
          return
            ( EC.Int (D.reify disc),
              C.SigmaElim C.false 0 layout prefixVars cursorVar bindFields,
              chain
            )

alignFreeVariable :: Handle -> Context -> [BinderF TM.Type] -> C.Comp -> App C.Comp
alignFreeVariable h context fvs e = do
  fvs' <- dropFst <$> clarifyBinder h context fvs
  liftIO $ Linearize.linearizeUser (linearizeHandle h) (map Linearize.owned fvs') e

clarifyMagic :: Handle -> Context -> M.Magic BLT.BaseLowType TM.Type TM.Term -> App C.Comp
clarifyMagic h context der = do
  case der of
    M.LowMagic magic -> do
      case magic of
        LM.Cast _ _ value -> do
          (valueVarName, value', valueVar) <- clarifyPlus h context value
          return $
            Utility.bindLet [(valueVarName, value')] $
              C.Primitive (C.Magic (LM.Cast () () valueVar))
        LM.Store lt _ value pointer -> do
          (valueVarName, value', valueVar) <- clarifyPlus h context value
          (pointerVarName, pointer', pointerVar) <- clarifyPlus h context pointer
          return $
            Utility.bindLet [(valueVarName, value'), (pointerVarName, pointer')] $
              C.Primitive (C.Magic (LM.Store lt () valueVar pointerVar))
        LM.Load lt pointer -> do
          (pointerVarName, pointer', pointerVar) <- clarifyPlus h context pointer
          return $
            Utility.bindLet [(pointerVarName, pointer')] $
              C.Primitive (C.Magic (LM.Load lt pointerVar))
        LM.Shift pointer offset -> do
          (pointerVarName, pointer', pointerVar) <- clarifyPlus h context pointer
          (offsetVarName, offset', offsetVar) <- clarifyPlus h context offset
          return $
            Utility.bindLet [(pointerVarName, pointer'), (offsetVarName, offset')] $
              C.Primitive (C.Magic (LM.Shift pointerVar offsetVar))
        LM.Alloca lt size -> do
          (sizeVarName, size', sizeVar) <- clarifyPlus h context size
          return $
            Utility.bindLet [(sizeVarName, size')] $
              C.Primitive (C.Magic (LM.Alloca lt sizeVar))
        LM.External domList cod extFunName args varArgAndTypeList -> do
          (xs, args', xsAsVars) <- unzip3 <$> mapM (clarifyPlus h context) args
          let (varArgs, varTypes) = unzip varArgAndTypeList
          (ys, varArgs', ysAsVarArgs) <- unzip3 <$> mapM (clarifyPlus h context) varArgs
          return $
            Utility.bindLet (zip xs args' ++ zip ys varArgs') $
              C.Primitive (C.Magic (LM.External domList cod extFunName xsAsVars (zip ysAsVarArgs varTypes)))
        LM.Global name lt ->
          return $ C.Primitive (C.Magic (LM.Global name lt))
        LM.OpaqueValue e ->
          clarifyTerm h context e
        LM.CallType func arg1 arg2 arg3 -> do
          (funcVarName, func', funcVar) <- clarifyPlus h context func
          (arg1VarName, arg1', arg1Var) <- clarifyPlus h context arg1
          (arg2VarName, arg2', arg2Var) <- clarifyPlus h context arg2
          (arg3VarName, arg3', arg3Var) <- clarifyPlus h context arg3
          return $
            Utility.bindLet [(funcVarName, func'), (arg1VarName, arg1'), (arg2VarName, arg2'), (arg3VarName, arg3')] $
              C.Primitive (C.Magic (LM.CallType funcVar arg1Var arg2Var arg3Var))
    M.Calloc _ num size -> do
      (numVarName, num', numVar) <- clarifyPlus h context num
      (sizeVarName, size', sizeVar) <- clarifyPlus h context size
      return $
        Utility.bindLet [(numVarName, num'), (sizeVarName, size')] $
          C.Primitive (C.Calloc numVar sizeVar)
    M.Malloc _ size -> do
      (sizeVarName, size', sizeVar) <- clarifyPlus h context size
      return $
        Utility.bindLet [(sizeVarName, size')] $
          C.Primitive (C.Alloc sizeVar)
    M.MallocOpaque _ size -> do
      (sizeVarName, size', sizeVar) <- clarifyPlus h context size
      return $
        Utility.bindLet [(sizeVarName, size')] $
          C.Primitive (C.AllocOpaque sizeVar)
    M.Realloc _ ptr size -> do
      (ptrVarName, ptr', ptrVar) <- clarifyPlus h context ptr
      (sizeVarName, size', sizeVar) <- clarifyPlus h context size
      return $
        Utility.bindLet [(ptrVarName, ptr'), (sizeVarName, size')] $
          C.Primitive (C.Realloc ptrVar sizeVar)
    M.Free _ ptr -> do
      (ptrVarName, ptr', ptrVar) <- clarifyPlus h context ptr
      return $
        Utility.bindLet [(ptrVarName, ptr')] $
          C.Free ptrVar Nothing (C.UpIntro C.null)
    M.InspectType {} ->
      error "InspectType should be evaluated during inline expansion"
    M.EqType {} ->
      error "EqType should be evaluated during inline expansion"
    M.ShowType _ ->
      error "ShowType should be evaluated during inline expansion"
    M.TextCons {} ->
      error "TextCons should be evaluated during inline expansion"
    M.TextUncons _ _ ->
      error "TextUncons should be evaluated during inline expansion"
    M.MakeSwitch {} ->
      error "MakeSwitch should be evaluated during inline expansion"
    M.FreeVariables {} ->
      error "FreeVariables should be evaluated during inline expansion"
    M.CompileError {} ->
      error "CompileError should be evaluated during inline expansion"
    M.GetOriginFileName ->
      error "GetOriginFileName should be evaluated during inline expansion"
    M.GetOriginLine ->
      error "GetOriginLine should be evaluated during inline expansion"
    M.GetOriginColumn ->
      error "GetOriginColumn should be evaluated during inline expansion"

liftLetRec ::
  Handle ->
  Context ->
  Hint ->
  AttrL.Attr TM.Type ->
  BinderF TM.Type ->
  [BinderF TM.Type] ->
  [BinderF TM.Type] ->
  [(BinderF TM.Type, TM.Term)] ->
  TM.Term ->
  App Context
liftLetRec h context m attr mxt@(_, _, x, _) impParams expParams defaultParams e = do
  let AttrL.Attr {name, isDestinationPassing, codType} = attr
  let fvs = TM.chainOfLocalDef (chainEnv context) mxt (m :< TM.PiIntro attr impParams expParams defaultParams e)
  globalFuncID <- liftIO $ freshLocalNameID h (currentFunction context)
  closureID <- liftIO $ freshLocalNameID h (currentFunction context)
  let globalFuncName = DD.getMuDD (currentFunction context) x globalFuncID
  let closureName = DD.getLambdaDD (currentFunction context) name closureID
  let fixedParams = impParams ++ expParams
  let mxts = fixedParams ++ map fst defaultParams
  let destCodType = if isDestinationPassing then Just codType else Nothing
  let defaultValues = defaultLabelValues closureName fixedParams defaultParams
  shape <- makeClosureShape h context closureName destCodType fvs mxts defaultValues
  let context' = insertLocalFunction x shape context
  registerDefaultFunctions h context' closureName fvs impParams expParams defaultParams
  let appParams = fvs ++ mxts
  let baseConv = if isDestinationPassing then CC.destination codType else CC.normal
  let globalFuncConv = CC.withArguments (map argumentConventionOfBinder appParams) baseConv
  let globalFuncAttr = AttrVG.Attr {arity = Arity.fromInt (length appParams), isConstLike = False, isDestinationPassing}
  let callGlobalFunc = m :< TM.PiElim noTrace globalFuncConv (m :< TM.VarGlobal globalFuncAttr globalFuncName) [] (toVars appParams) []
  callGlobalFunc' <- clarifyTerm h (setCurrentFunction closureName $ extendContext mxts context') callGlobalFunc
  registerClosureCode h context' shape O.Transparent (getSourceFlags mxts) callGlobalFunc'
  registerLiftedFunction h context' globalFuncName appParams destCodType e
  return context'

toVars :: [BinderF TM.Type] -> [TM.Term]
toVars =
  map (\(mx, _, x, _) -> mx :< TM.Var x)

clarifyClosure ::
  Handle ->
  Context ->
  Maybe T.Text ->
  Maybe TM.Type ->
  [BinderF TM.Type] ->
  [BinderF TM.Type] ->
  [BinderF TM.Type] ->
  [(BinderF TM.Type, TM.Term)] ->
  TM.Term ->
  App C.Comp
clarifyClosure h context mName destCodType fvs impParams expParams defaultParams e = do
  let mxts = impParams ++ expParams ++ map fst defaultParams
  closureID <- liftIO $ freshLocalNameID h (currentFunction context)
  let name = DD.getLambdaDD (currentFunction context) mName closureID
  registerDefaultFunctions h context name fvs impParams expParams defaultParams
  let defaultValues = defaultLabelValues name (impParams ++ expParams) defaultParams
  let lambdaContext = setCurrentFunction name $ extendContext mxts context
  e' <- clarifyTerm h lambdaContext e
  returnClosure h context closureID mName O.Transparent destCodType fvs mxts (getSourceFlags mxts) defaultValues e'

registerLiftedFunction ::
  Handle ->
  Context ->
  DD.DefiniteDescription ->
  [BinderF TM.Type] ->
  Maybe TM.Type ->
  TM.Term ->
  App ()
registerLiftedFunction h context name binders destCodType body = do
  isAlreadyRegistered <- liftIO $ AuxEnv.checkIfAlreadyRegistered (auxEnvHandle h) name
  unless isAlreadyRegistered $ do
    let bodyContext = setCurrentFunction name context
    (params, body') <- clarifyBinderBody h bodyContext binders body
    envParam <- liftIO $ makeEnvParam h
    switchParam <- liftIO $ makeSwitchParam h
    let suffixParams = [fst envParam, fst switchParam]
    (destParam, body'') <-
      case destCodType of
        Just codType -> do
          codType' <- clarifyType h (extendContext binders bodyContext) codType
          liftIO $ toDestinationPassing h codType' body'
        Nothing ->
          return (Nothing, body')
    stmt <- liftIO $ defineWithSourceEntries h name O.Opaque destParam (getSourceFlags binders) params (map Linearize.owned params) suffixParams id body''
    liftIO $ AuxEnv.insert (auxEnvHandle h) name stmt

argumentConventionOfBinder :: BinderF TM.Type -> CC.Argument TM.Type
argumentConventionOfBinder (_, k, _, t) =
  if VK.isSource k
    then CC.Source t
    else CC.Plain

clarifyPlus :: Handle -> Context -> TM.Term -> App (Ident, C.Comp, C.Value)
clarifyPlus h context e = do
  e' <- clarifyTerm h context e
  (varName, var) <- liftIO $ Gensym.createVar (gensymHandle h) "var"
  return (varName, e', var)

clarifyResourceSize :: TM.Term -> App C.Comp
clarifyResourceSize resourceSize@(m :< _) = do
  case Resource.layoutOf resourceSize of
    Just Resource.Direct ->
      return $ Utility.returnIntComp Selector.directSize
    Just (Resource.Flattened byteSize) ->
      return $ Utility.returnIntComp (toInteger byteSize)
    Nothing ->
      raiseCritical m "clarifyResourceSize: the resource size was not reduced to an integer"

clarifyTypePlus :: Handle -> Context -> TM.Type -> App (Ident, C.Comp, C.Value)
clarifyTypePlus h context t = do
  t' <- clarifyType h context t
  (varName, var) <- liftIO $ Gensym.createVar (gensymHandle h) "var"
  return (varName, t', var)

clarifyBinder :: Handle -> Context -> [BinderF TM.Type] -> App [(Hint, Ident, C.Comp)]
clarifyBinder h context binder =
  case binder of
    [] ->
      return []
    ((m, k, x, t) : xts) -> do
      t' <- clarifyType h context t
      xts' <- clarifyBinder h (extendContext [(m, k, x, t)] context) xts
      return $ (m, x, t') : xts'

clarifyPrimOp :: Handle -> Context -> PrimOp -> Hint -> App C.Comp
clarifyPrimOp h context op m = do
  let (domList, _) = getTypeInfo op
  let paramTypeList = map (fromPrimNum m) domList
  (xs, varList) <- liftIO $ mapAndUnzipM (const (Gensym.createVar (gensymHandle h) "prim")) domList
  let mxts = zipWith (\x t -> (m, VK.normal, x, t)) xs paramTypeList
  closureID <- liftIO $ freshLocalNameID h (currentFunction context)
  let sourceFlags = map (const False) mxts
  let body = C.Primitive (C.PrimOp op varList)
  returnClosure h context closureID (Just "primOp") O.Transparent Nothing [] mxts sourceFlags [] body

freshLocalNameID :: Handle -> DD.DefiniteDescription -> IO Int
freshLocalNameID h owner = do
  supply <- readIORef (localNameSupplyRef h)
  let closureID = Map.lookupDefault 0 owner supply
  let supply' = Map.insert owner (closureID + 1) supply
  writeIORef (localNameSupplyRef h) supply'
  return closureID

returnClosure ::
  Handle ->
  Context ->
  Int ->
  Maybe T.Text ->
  O.Opacity ->
  Maybe TM.Type ->
  [BinderF TM.Type] -> -- list of free variables in `lam (x1, ..., xn). e` (this must be a closed chain)
  [BinderF TM.Type] -> -- the `(x1 : A1, ..., xn : An)` in `lam (x1 : A1, ..., xn : An). e`
  [Bool] -> -- which parameters are source-passing
  [C.Value] -> -- default argument labels
  C.Comp -> -- the `e` in `lam (x1, ..., xn). e`
  App C.Comp
returnClosure h context lamID mName opacity destCodType fvs xts sourceFlags defaultValues e = do
  let name = DD.getLambdaDD (currentFunction context) mName lamID
  shape <- makeClosureShape h context name destCodType fvs xts defaultValues
  registerClosureCode h context shape opacity sourceFlags e
  return $ closureOf h shape

makeClosureShape ::
  Handle ->
  Context ->
  DD.DefiniteDescription ->
  Maybe TM.Type ->
  [BinderF TM.Type] ->
  [BinderF TM.Type] ->
  [C.Value] ->
  App ClosureShape
makeClosureShape h context name destCodType fvs xts defaultValues = do
  env <- dropFst <$> clarifyBinder h context fvs
  envLayout <- closureEnvLayout h fvs
  envMux <- liftIO $ Sigma.closureEnvMux (sigmaHandle h) name envLayout env defaultValues
  return $
    ClosureShape
      { shapeName = name,
        shapeFreeVars = fvs,
        shapeParams = xts,
        shapeDestCodType = destCodType,
        shapeEnvLayout = envLayout,
        shapeEnv = env,
        shapeEnvMux = envMux
      }

registerClosureCode ::
  Handle ->
  Context ->
  ClosureShape ->
  O.Opacity ->
  [Bool] ->
  C.Comp ->
  App ()
registerClosureCode h context shape opacity sourceFlags e = do
  let ClosureShape {shapeName, shapeFreeVars, shapeParams, shapeDestCodType, shapeEnvLayout, shapeEnv} = shape
  isAlreadyRegistered <- liftIO $ AuxEnv.checkIfAlreadyRegistered (auxEnvHandle h) shapeName
  unless isAlreadyRegistered $ do
    xts'' <- dropFst <$> clarifyBinder h context shapeParams
    let codTypeContext = setCurrentFunction shapeName $ extendContext (shapeFreeVars ++ shapeParams) context
    destCodType' <- mapM (clarifyType h codTypeContext) shapeDestCodType
    let params = zipWith (\isSource param -> ClosureParam {paramBinder = Linearize.owned param, paramIsSource = isSource}) sourceFlags xts''
    liftIO $ registerClosure h shapeName opacity destCodType' params shapeEnvLayout shapeEnv e

closureOf :: Handle -> ClosureShape -> C.Comp
closureOf h shape = do
  let ClosureShape {..} = shape
  let arity = Arity.fromInt $ length shapeParams + if isJust shapeDestCodType then 3 else 2
  C.UpIntro $
    C.SigmaIntro
      (DI.closureLayout (dataSize h))
      [ shapeEnvMux,
        C.SigmaIntro shapeEnvLayout (map (C.VarLocal . fst) shapeEnv),
        C.VarGlobal shapeName arity
      ]

closureEnvLayout :: Handle -> [BinderF TM.Type] -> App CL.CellLayout
closureEnvLayout h fvs = do
  widths <- forM fvs $ \(m, _, _, t) -> do
    StorageWidth.storageWidthOf (dataHandle h) (optDataHandle h) (substHandle h) m t
  return $ CL.naturalCell (dataSize h) $ map CL.StoredDirect widths

data ClosureParam = ClosureParam
  { paramBinder :: Linearize.Binder,
    paramIsSource :: Bool
  }

registerClosure ::
  Handle ->
  DD.DefiniteDescription ->
  O.Opacity ->
  Maybe C.Comp ->
  [ClosureParam] ->
  CL.CellLayout ->
  [(Ident, C.Comp)] ->
  C.Comp ->
  IO ()
registerClosure h name opacity destCodType params envLayout fvs e = do
  (envVarName, envVar) <- Gensym.createVar (gensymHandle h) "env"
  (switchVarName, switchVar) <- Gensym.createVar (gensymHandle h) "switch"
  let envEntries = fvs
  (slotNameList, slotVarList) <- mapAndUnzipM (const $ Gensym.createVar (gensymHandle h) "slot") envEntries
  hole <- Gensym.newIdentFromText (gensymHandle h) "_"
  (destParam, e') <-
    case destCodType of
      Just codType ->
        toDestinationPassing h codType e
      Nothing ->
        return (Nothing, e)
  normalPrefix <- lambdaPrefixNormal h envLayout envEntries slotVarList envVar
  noeticPrefix <- lambdaPrefixNoetic h envLayout envEntries slotVarList envVar
  let allocList =
        map (\slotName -> (slotName, C.Primitive (C.Magic (LM.Alloca BLT.slot (intTerm (1 :: Int)))))) slotNameList
  let branchList = [(EC.Int 1, noeticPrefix)]
  enumElim <- Utility.getEnumElim (utilityHandle h) (envVarName : slotNameList) switchVar normalPrefix branchList
  let loadList =
        zipWith (\(x, _) slotVar -> (x, C.Primitive (C.Magic (LM.Load BLT.slot slotVar)))) envEntries slotVarList
  let unpackEnv = Utility.bindLet (allocList ++ [(hole, enumElim)] ++ loadList)
  let suffixParams = [envVarName, switchVarName]
  let paramBinders = map paramBinder params
  let xts = map (\binder -> (Linearize.binderName binder, Linearize.binderType binder)) paramBinders
  let sourceFlags = map paramIsSource params
  let linearBinders = map Linearize.owned fvs ++ paramBinders
  stmt <- defineWithSourceEntries h name opacity destParam sourceFlags xts linearBinders suffixParams unpackEnv e'
  AuxEnv.insert (auxEnvHandle h) name stmt

callClosure ::
  Handle ->
  CC.CallConv C.Comp ->
  C.Comp ->
  [(Ident, C.Comp, C.Value)] ->
  [(CC.Argument C.Comp, (Ident, C.Comp, C.Value))] ->
  [(CC.Argument C.Comp, Maybe (Ident, C.Comp, C.Value))] ->
  IO C.Comp
callClosure h kind e impArgs expArgsWithPassings defaultArgsWithPassings = do
  let flag = if CC.isNoetic kind then C.true else C.false
  let (passings, expArgs) = unzip expArgsWithPassings
  let (impNames, impComps, impVals) = unzip3 impArgs
  let (expNames, expComps, expVals) = unzip3 expArgs
  ((closureVarName, closureVar), envTypeVarName, (envVarName, envVar), (lamVarName, lamVar)) <- newClosureNames h
  defaultTriples <-
    resolveDefaultTriples h envTypeVarName envVar (impVals ++ expVals) defaultArgsWithPassings
  let (defNames, defComps, defVals) = unzip3 defaultTriples
  (expArgVals, expArgBindings) <- mapAndUnzipM (passExpArg h) (zip passings expVals)
  let args = impVals ++ expArgVals ++ defVals ++ [envVar, flag]
  callComp <- buildCall h kind lamVar args
  let closureLayout = DI.closureLayout (dataSize h)
  let overridesAllDefaults = all (isJust . snd) defaultArgsWithPassings
  let argBindings = zip (impNames ++ expNames ++ defNames) (impComps ++ expComps ++ defComps)
  (loadedEnvName, loadedEnvVar) <- Gensym.createVar (gensymHandle h) "env"
  let bindings = (envVarName, C.UpIntro loadedEnvVar) : argBindings
  let call = foldr ($) callComp expArgBindings
  body <-
    if overridesAllDefaults
      then return $ Utility.bindLet bindings call
      else Utility.bindShared (utilityHandle h) bindings call
  let release = if CC.isNoetic kind then C.false else C.true
  return $
    Utility.bindLet [(closureVarName, e)] $
      C.SigmaElim release 0 closureLayout [envTypeVarName, loadedEnvName, lamVarName] closureVar body

passExpArg :: Handle -> (CC.Argument C.Comp, C.Value) -> IO (C.Value, C.Comp -> C.Comp)
passExpArg h (argumentConvention, v) =
  case argumentConvention of
    CC.Plain ->
      return (v, id)
    CC.Source {} -> do
      (sourceName, sourceVar) <- Gensym.createVar (gensymHandle h) "source"
      (resultName, resultVar) <- Gensym.createVar (gensymHandle h) "result"
      let wrap callComp =
            C.UpElim sourceName (C.Primitive $ C.Share v) $
              C.UpElim resultName callComp $
                C.Free sourceVar Nothing (C.UpIntro resultVar)
      return (sourceVar, wrap)

resolveDefaultTriple ::
  Handle ->
  Ident ->
  C.Value ->
  [C.Value] ->
  (Int, Maybe (Ident, C.Comp, C.Value)) ->
  IO (Ident, C.Comp, C.Value)
resolveDefaultTriple h envTypeVarName envVar prefixVals (i, mOverride) =
  case mOverride of
    Just triple ->
      return triple
    Nothing -> do
      (labelName, labelVar) <- Gensym.createVar (gensymHandle h) "label"
      let labelSelector = Selector.selectorValue (Selector.defaultLabelSelector i)
      let labelComp = C.PiElimDownElim False (C.VarLocal envTypeVarName) [labelSelector, C.null, C.null]
      let defaultComp = Utility.bindLet [(labelName, labelComp)] $ callDefaultLabel envVar prefixVals labelVar
      (defaultName, defaultVar) <- Gensym.createVar (gensymHandle h) "arg"
      return (defaultName, defaultComp, defaultVar)

resolveDefaultTriples ::
  Handle ->
  Ident ->
  C.Value ->
  [C.Value] ->
  [(CC.Argument C.Comp, Maybe (Ident, C.Comp, C.Value))] ->
  IO [(Ident, C.Comp, C.Value)]
resolveDefaultTriples h envTypeVarName envVar fixedVals defaultArgs =
  resolveDefaultTriples' h envTypeVarName envVar fixedVals [] 0 defaultArgs

resolveDefaultTriples' ::
  Handle ->
  Ident ->
  C.Value ->
  [C.Value] ->
  [C.Value] ->
  Int ->
  [(CC.Argument C.Comp, Maybe (Ident, C.Comp, C.Value))] ->
  IO [(Ident, C.Comp, C.Value)]
resolveDefaultTriples' h envTypeVarName envVar fixedVals prevDefaultVals index defaultArgs =
  case defaultArgs of
    [] ->
      return []
    (_, mOverride) : rest -> do
      triple@(_, _, value) <-
        resolveDefaultTriple h envTypeVarName envVar (fixedVals ++ prevDefaultVals) (index, mOverride)
      restTriples <-
        resolveDefaultTriples' h envTypeVarName envVar fixedVals (prevDefaultVals ++ [value]) (index + 1) rest
      return (triple : restTriples)

buildCall ::
  Handle ->
  CC.CallConv C.Comp ->
  C.Value ->
  [C.Value] ->
  IO C.Comp
buildCall h kind lamVar args =
  case CC.destinationType kind of
    Just codType -> do
      sizeComp <- getSizeComp h codType
      return $ C.DestinationCall sizeComp lamVar args
    Nothing ->
      return $ C.PiElimDownElim False lamVar args

intTerm :: (Integral a) => a -> C.Value
intTerm i =
  C.Int slotIntSize (toInteger i)

callDefaultLabel :: C.Value -> [C.Value] -> C.Value -> C.Comp
callDefaultLabel envVar prefixVals labelVar =
  C.PiElimDownElim False labelVar (prefixVals ++ [envVar, C.true])

newClosureNames :: Handle -> IO ((Ident, C.Value), Ident, (Ident, C.Value), (Ident, C.Value))
newClosureNames h = do
  closureVarInfo <- Gensym.createVar (gensymHandle h) "closure"
  envTypeVarName <- Gensym.newIdentFromText (gensymHandle h) "env-type"
  envVarInfo <- Gensym.createVar (gensymHandle h) "env"
  lamVarInfo <- Gensym.createVar (gensymHandle h) "thunk"
  return (closureVarInfo, envTypeVarName, envVarInfo, lamVarInfo)

callPrimOp :: PrimOp -> [(Ident, C.Comp, C.Value)] -> C.Comp
callPrimOp op zexes = do
  let (zs, es', xs) = unzip3 zexes
  Utility.bindLet (zip zs es') (C.Primitive (C.PrimOp op xs))

dropFst :: [(a, b, c)] -> [(b, c)]
dropFst xyzs = do
  let (_, ys, zs) = unzip3 xyzs
  zip ys zs

lambdaPrefixNormal ::
  Handle ->
  CL.CellLayout ->
  [(Ident, C.Comp)] ->
  [C.Value] ->
  C.Value ->
  IO C.Comp
lambdaPrefixNormal h envLayout fvs slotVarList envVar = do
  body <- storeValuesInSlots h (map (C.VarLocal . fst) fvs) slotVarList
  return $ C.SigmaElim C.true 0 envLayout (map fst fvs) envVar body

lambdaPrefixNoetic ::
  Handle ->
  CL.CellLayout ->
  [(Ident, C.Comp)] ->
  [C.Value] ->
  C.Value ->
  IO C.Comp
lambdaPrefixNoetic h envLayout fvs slotVarList envVar = do
  body <- storeValuesInSlots h (map (C.VarLocal . fst) fvs) slotVarList
  body' <- Linearize.linearize (linearizeHandle h) (map Linearize.borrowed fvs) body
  return $ C.SigmaElim C.false 0 envLayout (map fst fvs) envVar body'

storeValuesInSlots ::
  Handle ->
  [C.Value] ->
  [C.Value] ->
  IO C.Comp
storeValuesInSlots h valueList slotVarList = do
  ignoredVarList <- mapM (const $ Gensym.newIdentFromText (gensymHandle h) "_") valueList
  let storeBinderList =
        zip ignoredVarList $
          zipWith
            (\value slotVar -> C.Primitive (C.Magic (LM.Store BLT.slot () value slotVar)))
            valueList
            slotVarList
  return $ Utility.bindLet storeBinderList (C.UpIntro C.null)
