module Kernel.Unravel.Unravel
  ( Handle,
    Result (..),
    new,
    unravel,
    unravelFromFile,
    checkTargetCapabilities,
    registerShiftMap,
    getSourceDependencyMap,
    getVisitedMainSourceList,
    unravel',
    unravelModule,
    getModuleList,
  )
where

import App.App (App)
import App.Run (raiseError, raiseError', runApp)
import CodeParser.Parser (runParser)
import Control.Monad
import Control.Monad.IO.Class (MonadIO (liftIO))
import Data.Foldable
import Data.HashMap.Strict qualified as Map
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.List (mapAccumL, sortOn)
import Data.Maybe (mapMaybe)
import Data.Sequence as Seq (Seq, empty, (><), (|>))
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Time
import Gensym.CreateHandle qualified as Gensym
import Kernel.Common.Artifact qualified as A
import Kernel.Common.Capability qualified as Capability
import Kernel.Common.CreateGlobalHandle qualified as Global
import Kernel.Common.CreateLocalHandle qualified as Local
import Kernel.Common.Handle.Global.Antecedent qualified as Antecedent
import Kernel.Common.Handle.Global.Artifact qualified as Artifact
import Kernel.Common.Handle.Global.Env (getMainModule)
import Kernel.Common.Handle.Global.Module qualified as Module
import Kernel.Common.Handle.Global.ModulePath qualified as ModulePath
import Kernel.Common.Handle.Global.Path qualified as Path
import Kernel.Common.Handle.Global.Platform qualified as Platform
import Kernel.Common.Handle.Global.Reuse qualified as Reuse
import Kernel.Common.Import
import Kernel.Common.ManageCache qualified as ManageCache
import Kernel.Common.Module
import Kernel.Common.Module qualified as M
import Kernel.Common.Module.AliasLink qualified as AliasLink
import Kernel.Common.Module.GetDependency qualified as GetDependency
import Kernel.Common.OutputKind qualified as OK
import Kernel.Common.Platform qualified as P
import Kernel.Common.Source qualified as Source
import Kernel.Common.Source.ShiftToLatest qualified as STL
import Kernel.Common.SourceDependencyMap (SourceDependencyMap)
import Kernel.Common.Target
import Kernel.Parse.Internal.Import qualified as Import
import Kernel.Parse.Internal.Program (parseHeader)
import Kernel.Unravel.VisitInfo qualified as VI
import Language.Common.ModuleAlias qualified as MA
import Language.Common.ModuleID qualified as MID
import Language.RawTerm.RawStmt (RawRequire (..), RawRequireItem (..))
import Logger.Debug qualified as Logger
import Logger.Hint
import Path
import Path.EnsureFileExistence (ensureFileExistence)
import Path.IO
import Path.Read (readTextFromPath)
import SyntaxTree.Series qualified as SE
import UnliftIO.Async (pooledForConcurrently)
import UnliftIO.Exception (tryAny)

type PublicEdgeMap =
  Map.HashMap MID.ModuleID (S.Set MID.ModuleID)

type PublicReachabilityMap =
  Map.HashMap MID.ModuleID (S.Set MID.ModuleID)

data Handle = Handle
  { globalHandle :: Global.Handle,
    visitEnvRef :: IORef (Map.HashMap (Path Abs File) VI.VisitInfo),
    activeSourceListRef :: IORef [Source.Source],
    sourceChildrenMapRef :: IORef (Map.HashMap (Path Abs File) [ImportItem]),
    sourceRequireMapRef :: IORef (Map.HashMap (Path Abs File) [(Hint, Capability.Capability)]),
    baseArtifactTimeMapRef :: IORef (Map.HashMap (Path Abs File) A.ArtifactTime),
    visitedMainSourceSetRef :: IORef (S.Set (Path Abs File))
  }

data Result = Result
  { resultSourceList :: [Source.Source],
    resultLiveSourceSet :: S.Set (Path Abs File)
  }

data Demand
  = ByPlatform
  | ByUniversality

new :: Global.Handle -> IO Handle
new globalHandle = do
  visitEnvRef <- newIORef Map.empty
  activeSourceListRef <- newIORef []
  sourceChildrenMapRef <- newIORef Map.empty
  sourceRequireMapRef <- newIORef Map.empty
  baseArtifactTimeMapRef <- newIORef Map.empty
  visitedMainSourceSetRef <- newIORef S.empty
  return $ Handle {..}

getVisitedMainSourceList :: Handle -> IO [Path Abs File]
getVisitedMainSourceList h =
  S.toList <$> readIORef (visitedMainSourceSetRef h)

unravel :: Handle -> Module -> Target -> App Result
unravel h someModule t = do
  liftIO $ Logger.report (Global.loggerHandle (globalHandle h)) "Resolving file dependencies"
  case t of
    Main t' -> do
      path <- entryPointPath someModule t'
      unravelFromFile h t someModule path
    WholeModule -> do
      registerShiftMap h
      unravelFoundational h t someModule
    SingleSource path -> do
      unravelFromFile h t someModule path

entryPointPath :: Module -> MainTarget -> App (Path Abs File)
entryPointPath someModule mainTarget =
  case mainTarget of
    Zen path _ ->
      return path
    Named targetName _ ->
      case getTargetPath someModule targetName of
        Just path ->
          return path
        Nothing ->
          raiseError' $ "No such target is defined: `" <> targetName <> "`"

checkTargetCapabilities :: Handle -> Module -> MainTarget -> App ()
checkTargetCapabilities h someModule mainTarget = do
  path <- entryPointPath someModule mainTarget
  source <- Module.sourceFromPath someModule path
  void $ checkCapabilities h (Main mainTarget) someModule [source]

unravelFromFile ::
  Handle ->
  Target ->
  Module ->
  Path Abs File ->
  App Result
unravelFromFile h t someModule path = do
  Module.sourceFromPath someModule path >>= unravel' h t someModule

unravel' :: Handle -> Target -> Module -> Source.Source -> App Result
unravel' h t someModule source = do
  registerShiftMap h
  prefetchSources h t [source]
  (_, sourceSeq) <- unravel'' h t source
  let sourceList = toList sourceSeq
  forM_ sourceSeq Source.ensureSourceExistence
  reportResolvedSources h sourceList
  liveSourceSet <- checkCapabilities h t someModule [source]
  return $ Result sourceList liveSourceSet

reportResolvedSources ::
  Handle ->
  [Source.Source] ->
  App ()
reportResolvedSources h sourceList = do
  let header = "Resolved " <> T.pack (show $ length sourceList) <> " source files:"
  let body = T.unlines $ map (T.pack . toFilePath . Source.sourceFilePath) sourceList
  liftIO $ Logger.report (Global.loggerHandle (globalHandle h)) $ header <> "\n" <> body

getSourceDependencyMap :: Handle -> [Source.Source] -> IO SourceDependencyMap
getSourceDependencyMap h sourceList = do
  sourceChildrenMap <- getSourceChildrenMap h
  return $ Map.fromList $ map (getSourceDependencies sourceChildrenMap) sourceList

getSourceDependencies ::
  Map.HashMap (Path Abs File) [ImportItem] ->
  Source.Source ->
  (Path Abs File, [Path Abs File])
getSourceDependencies sourceChildrenMap source = do
  let sourcePath = Source.sourceFilePath source
  let children = Map.lookupDefault [] sourcePath sourceChildrenMap
  (sourcePath, mapMaybe getSourceDependency children)

getSourceDependency :: ImportItem -> Maybe (Path Abs File)
getSourceDependency importItem = do
  case importItem of
    ImportItem _ source _ ->
      Just $ Source.sourceFilePath source
    StaticFileKey {} ->
      Nothing

registerShiftMap :: Handle -> App ()
registerShiftMap h = do
  isRegistered <- liftIO $ readIORef (Global.isShiftMapRegisteredRef (globalHandle h))
  unless isRegistered $ do
    axis <- liftIO newAxis
    let mainModule = getMainModule (Global.envHandle (globalHandle h))
    arrowList <- unravelAntecedentArrow h axis (extractModule mainModule)
    moduleList <- liftIO $ readIORef $ moduleListRef axis
    cAxis <- liftIO newCAxis
    compressedMap <- compressMap cAxis (Map.fromList arrowList) arrowList
    ensureNoCompatibleDependencyAliasCollision compressedMap moduleList
    let publicReachabilityMap = buildPublicReachabilityMap compressedMap moduleList
    liftIO $ writeIORef (Global.publicModuleReachabilityRef (globalHandle h)) publicReachabilityMap
    liftIO $ Antecedent.set (Global.antecedentHandle (globalHandle h)) compressedMap
    modulePathMap <- ModulePath.build (Global.modulePathHandle (globalHandle h))
    liftIO $ ModulePath.set (Global.modulePathHandle (globalHandle h)) modulePathMap
    let getDependencyHandle = GetDependency.new (Global.moduleHandle (globalHandle h)) (Global.antecedentHandle (globalHandle h))
    AliasLink.placeAliasLinks getDependencyHandle mainModule
    liftIO $ writeIORef (Global.isShiftMapRegisteredRef (globalHandle h)) True

buildPublicReachabilityMap :: Map.HashMap MID.ModuleID Module -> [Module] -> PublicReachabilityMap
buildPublicReachabilityMap compressedMap moduleList = do
  let edgeMap = Map.fromListWith S.union $ map (publicEdgeEntry compressedMap) moduleList
  closePublicEdgeMap edgeMap

publicEdgeEntry :: Map.HashMap MID.ModuleID Module -> Module -> (MID.ModuleID, S.Set MID.ModuleID)
publicEdgeEntry compressedMap currentModule = do
  let currentModule' = getCanonicalModule compressedMap currentModule
  let publicDependencyIDList = collectPublicDependencyIDs compressedMap currentModule'
  (moduleID currentModule', S.fromList publicDependencyIDList)

closePublicEdgeMap :: PublicEdgeMap -> PublicReachabilityMap
closePublicEdgeMap reachabilityMap = do
  let reachabilityMap' = Map.map (expandPublicReachability reachabilityMap) reachabilityMap
  if reachabilityMap' == reachabilityMap
    then reachabilityMap
    else closePublicEdgeMap reachabilityMap'

expandPublicReachability :: PublicReachabilityMap -> S.Set MID.ModuleID -> S.Set MID.ModuleID
expandPublicReachability reachabilityMap reachableSet =
  S.foldl' (includePublicReachable reachabilityMap) reachableSet reachableSet

includePublicReachable :: PublicReachabilityMap -> S.Set MID.ModuleID -> MID.ModuleID -> S.Set MID.ModuleID
includePublicReachable reachabilityMap reachableSet moduleID =
  S.union reachableSet $ Map.lookupDefault S.empty moduleID reachabilityMap

collectPublicDependencyIDs :: Map.HashMap MID.ModuleID Module -> Module -> [MID.ModuleID]
collectPublicDependencyIDs compressedMap currentModule = do
  let dependencyList = Map.toList $ moduleDependency currentModule
  flip mapMaybe dependencyList $ \(moduleAlias, dependency) -> do
    if MA.isPrivate moduleAlias
      then Nothing
      else do
        let dependencyID = MID.Library $ dependencyDigest dependency
        return $ getCanonicalModuleID compressedMap dependencyID

getCanonicalModule :: Map.HashMap MID.ModuleID Module -> Module -> Module
getCanonicalModule compressedMap currentModule = do
  let currentModuleID = moduleID currentModule
  case Map.lookup currentModuleID compressedMap of
    Just latestModule ->
      latestModule
    Nothing ->
      currentModule

ensureNoCompatibleDependencyAliasCollision :: Map.HashMap MID.ModuleID Module -> [Module] -> App ()
ensureNoCompatibleDependencyAliasCollision compressedMap moduleList =
  forM_ moduleList $ \currentModule -> do
    let dependencyList = Map.toList $ moduleDependency currentModule
    ensureNoDirectCompatibleDependencyAliasCollision' currentModule compressedMap Map.empty dependencyList

ensureNoDirectCompatibleDependencyAliasCollision' ::
  Module ->
  Map.HashMap MID.ModuleID Module ->
  Map.HashMap MID.ModuleID MA.ModuleAlias ->
  [(MA.ModuleAlias, Dependency)] ->
  App ()
ensureNoDirectCompatibleDependencyAliasCollision' currentModule compressedMap seen dependencyList = do
  case dependencyList of
    [] ->
      return ()
    (moduleAlias, dependency) : rest -> do
      let dependencyID = MID.Library $ dependencyDigest dependency
      let canonicalID = getCanonicalModuleID compressedMap dependencyID
      case Map.lookup canonicalID seen of
        Just existingAlias ->
          raiseError' $
            "Dependency aliases `"
              <> MA.reify existingAlias
              <> "` and `"
              <> MA.reify moduleAlias
              <> "` in module `"
              <> MID.reify (moduleID currentModule)
              <> "` point to the same compatible module `"
              <> MID.reify canonicalID
              <> "`"
        Nothing -> do
          let seen' = Map.insert canonicalID moduleAlias seen
          ensureNoDirectCompatibleDependencyAliasCollision' currentModule compressedMap seen' rest

getCanonicalModuleID :: Map.HashMap MID.ModuleID Module -> MID.ModuleID -> MID.ModuleID
getCanonicalModuleID compressedMap dependencyID =
  maybe dependencyID moduleID (Map.lookup dependencyID compressedMap)

type VisitMap =
  Map.HashMap (Path Abs File) VI.VisitInfo

newAxis :: IO Axis
newAxis = do
  visitMapRef <- liftIO $ newIORef Map.empty
  activePathListRef <- liftIO $ newIORef []
  moduleListRef <- liftIO $ newIORef []
  return Axis {..}

data Axis = Axis
  { visitMapRef :: IORef VisitMap,
    activePathListRef :: IORef [Path Abs File],
    moduleListRef :: IORef [Module]
  }

unravelAntecedentArrow :: Handle -> Axis -> Module -> App [(MID.ModuleID, Module)]
unravelAntecedentArrow h axis currentModule = do
  visitMap <- liftIO $ readIORef $ visitMapRef axis
  let moduleHandle = Global.moduleHandle (globalHandle h)
  path <- Module.getModuleFilePath moduleHandle Nothing (moduleID currentModule)
  case Map.lookup path visitMap of
    Just VI.Active -> do
      pathList <- liftIO $ readIORef $ activePathListRef axis
      raiseCyclicPath path pathList
    Just VI.Finish ->
      return []
    Nothing -> do
      liftIO $ modifyIORef' (visitMapRef axis) $ Map.insert path VI.Active
      liftIO $ modifyIORef' (activePathListRef axis) $ (:) path
      liftIO $ modifyIORef' (moduleListRef axis) $ (:) currentModule
      let children = map (MID.Library . dependencyDigest . snd) $ Map.toList $ moduleDependency currentModule
      arrows <- fmap concat $ forM children $ \moduleID -> do
        path' <- Module.getModuleFilePath moduleHandle Nothing moduleID
        Module.readModule moduleHandle path' >>= unravelAntecedentArrow h axis
      liftIO $ modifyIORef' (visitMapRef axis) $ Map.insert path VI.Finish
      liftIO $ modifyIORef' (activePathListRef axis) (drop 1)
      return $ getAntecedentArrow currentModule ++ arrows

unravelModule :: Handle -> Module -> App [Module]
unravelModule h currentModule = do
  axis <- liftIO newAxis
  unravelModule' h axis currentModule

unravelModule' :: Handle -> Axis -> Module -> App [Module]
unravelModule' h axis currentModule = do
  visitMap <- liftIO $ readIORef $ visitMapRef axis
  let moduleHandle = Global.moduleHandle (globalHandle h)
  path <- Module.getModuleFilePath moduleHandle Nothing (moduleID currentModule)
  case Map.lookup path visitMap of
    Just VI.Active -> do
      pathList <- liftIO $ readIORef $ activePathListRef axis
      raiseCyclicPath path pathList
    Just VI.Finish ->
      return []
    Nothing -> do
      liftIO $ modifyIORef' (visitMapRef axis) $ Map.insert path VI.Active
      liftIO $ modifyIORef' (activePathListRef axis) $ (:) path
      let children = map (MID.Library . dependencyDigest . snd) $ Map.toList $ moduleDependency currentModule
      arrows <- fmap concat $ forM children $ \moduleID -> do
        path' <- Module.getModuleFilePath moduleHandle Nothing moduleID
        b <- doesFileExist path'
        if b
          then Module.readModule moduleHandle path' >>= unravelModule' h axis
          else return []
      liftIO $ modifyIORef' (visitMapRef axis) $ Map.insert path VI.Finish
      liftIO $ modifyIORef' (activePathListRef axis) (drop 1)
      return $ currentModule : arrows

getModuleList :: Handle -> [Source.Source] -> App [Module]
getModuleList h sourceList = do
  let moduleList = map Source.sourceModule sourceList
  let mainModule = extractModule $ getMainModule (Global.envHandle (globalHandle h))
  compressedMap <- liftIO $ Antecedent.get (Global.antecedentHandle (globalHandle h))
  (_, reversedIDList) <- collectDependedFirst (Global.moduleHandle (globalHandle h)) compressedMap (S.empty, []) mainModule
  let moduleMap = Map.fromList $ map (\m -> (moduleID m, m)) moduleList
  return $ mapMaybe (`Map.lookup` moduleMap) $ reverse reversedIDList

collectDependedFirst ::
  Module.Handle ->
  Map.HashMap MID.ModuleID Module ->
  (S.Set MID.ModuleID, [MID.ModuleID]) ->
  Module ->
  App (S.Set MID.ModuleID, [MID.ModuleID])
collectDependedFirst moduleHandle compressedMap (visited, reversedIDList) currentModule = do
  let currentID = moduleID currentModule
  if S.member currentID visited
    then return (visited, reversedIDList)
    else do
      let dependencyList = sortOn (MA.reify . fst) $ Map.toList $ moduleDependency currentModule
      dependencyModuleList <- forM dependencyList $ \(_, dependency) -> do
        let dependencyID = MID.Library $ dependencyDigest dependency
        case Map.lookup dependencyID compressedMap of
          Just dependencyModule ->
            return dependencyModule
          Nothing ->
            Module.getModuleFilePath moduleHandle Nothing dependencyID >>= Module.readModule moduleHandle
      (visited', reversedIDList') <-
        foldM
          (collectDependedFirst moduleHandle compressedMap)
          (S.insert currentID visited, reversedIDList)
          dependencyModuleList
      return (visited', currentID : reversedIDList')

unravel'' :: Handle -> Target -> Source.Source -> App (A.ArtifactTime, Seq Source.Source)
unravel'' h t source = do
  visitEnv <- liftIO $ readIORef (visitEnvRef h)
  let path = Source.sourceFilePath source
  case Map.lookup path visitEnv of
    Just VI.Active -> do
      activeSourceList <- liftIO $ readIORef (activeSourceListRef h)
      raiseCyclicPath path (map Source.sourceFilePath activeSourceList)
    Just VI.Finish -> do
      artifactTime <- Artifact.lookupOrCritical (Global.artifactHandle (globalHandle h)) path
      return (artifactTime, Seq.empty)
    Nothing -> do
      when (M.moduleID (Source.sourceModule source) == MID.Main) $ do
        liftIO $ modifyIORef' (visitedMainSourceSetRef h) $ S.insert path
      liftIO $ insertToVisitEnv h path VI.Active
      liftIO $ pushActiveSource h source
      children <- getChildren h source
      results <- forM children $ \item -> do
        (childArtifactTimeOrNone, childSeq) <- unravelImportItem h t item
        return (item, childArtifactTimeOrNone, childSeq)
      _ <- liftIO $ popActiveSource h
      liftIO $ insertToVisitEnv h path VI.Finish
      baseArtifactTime <- getBaseArtifactTime h t source
      let artifactTimeList = [childTime | (_, Just childTime, _) <- results]
      let liveArtifactTimeList = [childTime | (item, Just childTime, _) <- results, isItemLiveIn (targetEnvironment h) item]
      let seqList = [childSeq | (_, _, childSeq) <- results]
      let artifactTime = getArtifactTime artifactTimeList liveArtifactTimeList baseArtifactTime
      liftIO $ Artifact.insert (Global.artifactHandle (globalHandle h)) (Source.sourceFilePath source) artifactTime
      return (artifactTime, foldl' (><) Seq.empty seqList |> source)

insertToVisitEnv :: Handle -> Path Abs File -> VI.VisitInfo -> IO ()
insertToVisitEnv h k v =
  modifyIORef' (visitEnvRef h) $ Map.insert k v

pushActiveSource :: Handle -> Source.Source -> IO ()
pushActiveSource h source =
  modifyIORef' (activeSourceListRef h) $ (:) source

popActiveSource :: Handle -> IO ()
popActiveSource h =
  modifyIORef' (activeSourceListRef h) (drop 1)

unravelImportItem :: Handle -> Target -> ImportItem -> App (Maybe A.ArtifactTime, Seq Source.Source)
unravelImportItem h t importItem = do
  case importItem of
    ImportItem _ source _ -> do
      (artifactTime, sourceSeq) <- unravel'' h t source
      return (Just artifactTime, sourceSeq)
    StaticFileKey {} ->
      return (Nothing, Seq.empty)

unravelFoundational :: Handle -> Target -> Module -> App Result
unravelFoundational h t someModule = do
  let shiftToLatestHandle = STL.new (Global.antecedentHandle (globalHandle h))
  children <- Module.getAllSourceInModule someModule
  children' <- mapM (STL.shiftToLatest shiftToLatestHandle) children
  prefetchSources h t children'
  seqList <- mapM (fmap snd . unravel'' h t) children'
  let sourceList = toList $ foldl' (><) Seq.empty seqList
  reportResolvedSources h sourceList
  liveSourceSet <- checkCapabilities h t someModule children'
  return $ Result sourceList liveSourceSet

getArtifactTime :: [A.ArtifactTime] -> [A.ArtifactTime] -> A.ArtifactTime -> A.ArtifactTime
getArtifactTime artifactTimeList liveArtifactTimeList artifactTime = do
  let definitionCacheTime = getItemTime' (map A.definitionCacheTime artifactTimeList) $ A.definitionCacheTime artifactTime
  let llvmTime = getItemTime' (map A.llvmTime liveArtifactTimeList) $ A.llvmTime artifactTime
  let objectTime = getItemTime' (map A.objectTime liveArtifactTimeList) $ A.objectTime artifactTime
  A.ArtifactTime {definitionCacheTime, llvmTime, objectTime}

prefetchSources :: Handle -> Target -> [Source.Source] -> App ()
prefetchSources h t roots =
  prefetchFrontiers h t (S.fromList $ map Source.sourceFilePath roots) roots

prefetchFrontiers :: Handle -> Target -> S.Set (Path Abs File) -> [Source.Source] -> App ()
prefetchFrontiers h t visited frontier =
  unless (null frontier) $ do
    results <- liftIO $ pooledForConcurrently frontier $ tryAny . runApp . prefetchSource h t
    let candidates = concat [children | Right (Right children) <- results]
    let (visited', nextFrontier) = foldl' collectUnvisitedSource (visited, []) candidates
    prefetchFrontiers h t visited' (reverse nextFrontier)

collectUnvisitedSource ::
  (S.Set (Path Abs File), [Source.Source]) ->
  Source.Source ->
  (S.Set (Path Abs File), [Source.Source])
collectUnvisitedSource (visited, acc) source = do
  let path = Source.sourceFilePath source
  if S.member path visited
    then (visited, acc)
    else (S.insert path visited, source : acc)

prefetchSource :: Handle -> Target -> Source.Source -> App [Source.Source]
prefetchSource h t source = do
  children <- getChildren h source
  _ <- getBaseArtifactTime h t source
  return [childSource | ImportItem _ childSource _ <- children]

getBaseArtifactTime :: Handle -> Target -> Source.Source -> App A.ArtifactTime
getBaseArtifactTime h t source =
  rememberByPath (baseArtifactTimeMapRef h) (Source.sourceFilePath source) $ do
    children <- getChildren h source
    let staticFilePathList = [path | StaticFileKey staticFileList <- children, (_, path) <- staticFileList]
    readBaseArtifactTime (globalHandle h) t source staticFilePathList

readBaseArtifactTime :: Global.Handle -> Target -> Source.Source -> [(Hint, Path Abs File)] -> App A.ArtifactTime
readBaseArtifactTime gh t source staticFilePathList = do
  let h = Global.pathHandle gh
  sourceModTime <- getModificationTime $ Source.sourceFilePath source
  staticFileModTimeList <- forM staticFilePathList $ \(m, path) -> do
    ensureFileExistence path m
    getModificationTime path
  let inputModTimeList = sourceModTime : staticFileModTimeList
  liftIO $
    Artifact.insertInputModTimes (Global.artifactHandle gh) (Source.sourceFilePath source) $
      map ManageCache.toRecordedModTime inputModTimeList
  cachePath <- Path.getDefinitionCachePath h t source
  definitionCacheTime <- liftIO $ getFreshCacheTime inputModTimeList cachePath
  case t of
    Main {} -> do
      llvmTime <- Path.sourceToOutputPath h t OK.LLVM source >>= liftIO . getFreshDerivedTime definitionCacheTime
      objectTime <- Path.sourceToOutputPath h t OK.Object source >>= liftIO . getFreshDerivedTime definitionCacheTime
      return A.ArtifactTime {definitionCacheTime, llvmTime, objectTime}
    WholeModule ->
      return A.ArtifactTime {definitionCacheTime, llvmTime = Nothing, objectTime = Nothing}
    SingleSource {} ->
      return A.ArtifactTime {definitionCacheTime, llvmTime = Nothing, objectTime = Nothing}

getItemTime' ::
  [Maybe UTCTime] ->
  Maybe UTCTime ->
  Maybe UTCTime
getItemTime' mTimeList mTime = do
  case (mTime, sequence mTimeList) of
    (Nothing, _) ->
      Nothing
    (_, Nothing) ->
      Nothing
    (Just time, Just childTimeList) -> do
      if all (time >=) childTimeList
        then Just time
        else Nothing

getFreshCacheTime :: [UTCTime] -> Path Abs File -> IO (Maybe UTCTime)
getFreshCacheTime inputModTimeList cachePath = do
  existsCache <- doesFileExist cachePath
  if not existsCache
    then return Nothing
    else do
      cacheModTime <- getModificationTime cachePath
      recordedModTimeList <- ManageCache.readRecordedInputModTimes cachePath
      if all (cacheModTime >) inputModTimeList && recordedModTimeList == Just (map ManageCache.toRecordedModTime inputModTimeList)
        then return $ Just cacheModTime
        else return Nothing

getFreshDerivedTime :: Maybe UTCTime -> Path Abs File -> IO (Maybe UTCTime)
getFreshDerivedTime definitionCacheTime itemPath = do
  case definitionCacheTime of
    Nothing ->
      return Nothing
    Just cacheModTime -> do
      existsItem <- doesFileExist itemPath
      if not existsItem
        then return Nothing
        else do
          itemModTime <- getModificationTime itemPath
          if itemModTime >= cacheModTime
            then return $ Just itemModTime
            else return Nothing

raiseCyclicPath :: Path Abs File -> [Path Abs File] -> App a
raiseCyclicPath path pathList = do
  let m = newSourceHint path
  let cyclicPathList = reverse $ path : pathList
  raiseError m $ "Found a cyclic import:\n" <> showCycle (map (T.pack . toFilePath) cyclicPathList)

showCycle :: [T.Text] -> T.Text
showCycle textList =
  case textList of
    [] ->
      ""
    [text] ->
      text
    text : ps ->
      "     " <> text <> showCycle' ps

showCycle' :: [T.Text] -> T.Text
showCycle' textList =
  case textList of
    [] ->
      ""
    [text] ->
      "\n  ~> " <> text
    text : ps ->
      "\n  ~> " <> text <> showCycle' ps

getChildren :: Handle -> Source.Source -> App [ImportItem]
getChildren h currentSource =
  rememberByPath (sourceChildrenMapRef h) (Source.sourceFilePath currentSource) $ do
    localHandle <- Local.new (globalHandle h) currentSource
    parseSourceHeader h localHandle currentSource

parseSourceHeader :: Handle -> Local.Handle -> Source.Source -> App [ImportItem]
parseSourceHeader h localHandle currentSource = do
  Source.ensureSourceExistence currentSource
  let filePath = Source.sourceFilePath currentSource
  (importList, requireList) <- Reuse.rememberHeader (Global.reuseHandle (globalHandle h)) filePath $ do
    fileContent <- readTextFromPath filePath
    snd <$> runParser filePath fileContent False parseHeader
  requiredList <- mapM interpretRequireItem $ concatMap (SE.extract . requireItemsOf . fst) requireList
  liftIO $ insertAtomically (sourceRequireMapRef h) filePath requiredList
  let m = newSourceHint filePath
  gensymHandle <- liftIO Gensym.createHandle
  let importHandle = Import.new gensymHandle (globalHandle h) localHandle
  Import.interpretImport importHandle m currentSource importList

requireItemsOf :: RawRequire -> SE.Series RawRequireItem
requireItemsOf (RawRequire _ _ requireItems _) =
  requireItems

interpretRequireItem :: RawRequireItem -> App (Hint, Capability.Capability)
interpretRequireItem (RawRequireItem m name) = do
  case Capability.reflect name of
    Just capability ->
      return (m, capability)
    Nothing ->
      raiseError m $ "No such capability exists: `" <> name <> "`"

targetEnvironment :: Handle -> S.Set Capability.Capability
targetEnvironment h =
  Capability.providedBy $ Platform.getTargetPlatform $ Global.platformHandle $ globalHandle h

demandList :: Handle -> Target -> Module -> [(Demand, S.Set Capability.Capability)]
demandList h t someModule =
  if moduleUniversal someModule
    then map ((,) ByUniversality) Capability.everyProvidedSet
    else case t of
      Main _ ->
        [(ByPlatform, targetEnvironment h)]
      _ ->
        []

checkCapabilities :: Handle -> Target -> Module -> [Source.Source] -> App (S.Set (Path Abs File))
checkCapabilities h t someModule roots = do
  sourceChildrenMap <- liftIO $ getSourceChildrenMap h
  let (graph, rootNodes) = buildSourceGraph sourceChildrenMap roots
  forM_ (demandList h t someModule) $ \(demand, environment) ->
    void $ walkReachable graph environment (ensureCapabilitiesAreProvided h demand environment) rootNodes
  reachable <- walkReachable graph (targetEnvironment h) (\_ _ -> return ()) rootNodes
  return $ S.fromList $ map (graphPaths graph IntMap.!) $ IntSet.toList reachable

data SourceGraph = SourceGraph
  { graphPaths :: IntMap.IntMap (Path Abs File),
    graphEdges :: IntMap.IntMap [(Liveness, Source.Source, Int)]
  }

data GraphBuilder = GraphBuilder
  { builderPathIndices :: Map.HashMap (Path Abs File) Int,
    builderPaths :: IntMap.IntMap (Path Abs File),
    builderEdges :: IntMap.IntMap [(Liveness, Source.Source, Int)],
    builderSize :: Int
  }

buildSourceGraph ::
  Map.HashMap (Path Abs File) [ImportItem] ->
  [Source.Source] ->
  (SourceGraph, [(Source.Source, Int)])
buildSourceGraph sourceChildrenMap roots = do
  let emptyBuilder =
        GraphBuilder
          { builderPathIndices = Map.empty,
            builderPaths = IntMap.empty,
            builderEdges = IntMap.empty,
            builderSize = 0
          }
  let (rootBuilder, rootIndices) = mapAccumL getOrAssignIndex emptyBuilder (map Source.sourceFilePath roots)
  let builder = expandSourceGraph sourceChildrenMap rootBuilder 0
  let graph = SourceGraph {graphPaths = builderPaths builder, graphEdges = builderEdges builder}
  (graph, zip roots rootIndices)

expandSourceGraph :: Map.HashMap (Path Abs File) [ImportItem] -> GraphBuilder -> Int -> GraphBuilder
expandSourceGraph sourceChildrenMap builder i =
  if i == builderSize builder
    then builder
    else do
      let path = builderPaths builder IntMap.! i
      let importItems = Map.lookupDefault [] path sourceChildrenMap
      let children = [(liveness, childSource) | ImportItem liveness childSource _ <- importItems]
      let childPaths = map (Source.sourceFilePath . snd) children
      let (builder', childIndices) = mapAccumL getOrAssignIndex builder childPaths
      let edges = zipWith (\(liveness, childSource) j -> (liveness, childSource, j)) children childIndices
      let builder'' = builder' {builderEdges = IntMap.insert i edges (builderEdges builder')}
      expandSourceGraph sourceChildrenMap builder'' (i + 1)

getOrAssignIndex :: GraphBuilder -> Path Abs File -> (GraphBuilder, Int)
getOrAssignIndex builder path =
  case Map.lookup path (builderPathIndices builder) of
    Just i ->
      (builder, i)
    Nothing -> do
      let i = builderSize builder
      let builder' =
            builder
              { builderPathIndices = Map.insert path i (builderPathIndices builder),
                builderPaths = IntMap.insert i path (builderPaths builder),
                builderSize = i + 1
              }
      (builder', i)

walkReachable ::
  SourceGraph ->
  S.Set Capability.Capability ->
  ([Source.Source] -> Source.Source -> App ()) ->
  [(Source.Source, Int)] ->
  App IntSet.IntSet
walkReachable graph environment visit roots = do
  visitedRef <- liftIO $ newIORef IntSet.empty
  let go reversedChain (source, i) = do
        visited <- liftIO $ readIORef visitedRef
        unless (IntSet.member i visited) $ do
          liftIO $ modifyIORef' visitedRef $ IntSet.insert i
          visit (reverse reversedChain) source
          forM_ (IntMap.findWithDefault [] i (graphEdges graph)) $ \(liveness, childSource, j) ->
            when (isLiveIn environment liveness) $
              go (source : reversedChain) (childSource, j)
  mapM_ (go []) roots
  liftIO $ readIORef visitedRef

ensureCapabilitiesAreProvided ::
  Handle ->
  Demand ->
  S.Set Capability.Capability ->
  [Source.Source] ->
  Source.Source ->
  App ()
ensureCapabilitiesAreProvided h demand environment importChain source = do
  requireMap <- liftIO $ readIORef (sourceRequireMapRef h)
  let requiredList = Map.lookupDefault [] (Source.sourceFilePath source) requireMap
  forM_ requiredList $ \(m, capability) -> do
    unless (S.member capability environment) $ do
      let (blamed, blamedChain) = blame h m $ importChain ++ [source]
      modulePathMap <- liftIO $ ModulePath.get (Global.modulePathHandle (globalHandle h))
      chainText <- liftIO $ mapM (ModulePath.renderCanonicalSource modulePathMap) blamedChain
      raiseError blamed $
        renderUnavailable demand (Global.platformHandle (globalHandle h)) capability
          <> renderImportChain chainText

blame :: Handle -> Hint -> [Source.Source] -> (Hint, [Source.Source])
blame h m importChain = do
  let mainModuleID = moduleID $ extractModule $ getMainModule (Global.envHandle (globalHandle h))
  let isInside source = moduleID (Source.sourceModule source) == mainModuleID
  case span isInside importChain of
    (inside@(_ : _), outside@(firstOutside : _))
      | Just importHint <- Source.sourceHint firstOutside ->
          (importHint, last inside : outside)
    _ ->
      (m, [])

renderImportChain :: [T.Text] -> T.Text
renderImportChain chainText =
  if null chainText
    then ""
    else ":\n" <> showCycle chainText

renderUnavailable :: Demand -> Platform.Handle -> Capability.Capability -> T.Text
renderUnavailable demand platformHandle capability =
  case demand of
    ByPlatform ->
      "`" <> Capability.reify capability <> "` is not available on " <> P.reifyName (Platform.getTargetPlatform platformHandle)
    ByUniversality ->
      "A universal module cannot require `" <> Capability.reify capability <> "`"

getSourceChildrenMap :: Handle -> IO (Map.HashMap (Path Abs File) [ImportItem])
getSourceChildrenMap h =
  readIORef (sourceChildrenMapRef h)

rememberByPath :: IORef (Map.HashMap (Path Abs File) v) -> Path Abs File -> App v -> App v
rememberByPath ref path compute = do
  table <- liftIO $ readIORef ref
  case Map.lookup path table of
    Just value ->
      return value
    Nothing -> do
      value <- compute
      liftIO $ insertAtomically ref path value
      return value

insertAtomically :: IORef (Map.HashMap (Path Abs File) v) -> Path Abs File -> v -> IO ()
insertAtomically ref k v =
  atomicModifyIORef' ref $ \m -> (Map.insert k v m, ())

getAntecedentArrow :: Module -> [(MID.ModuleID, Module)]
getAntecedentArrow someModule = do
  let antecedents = moduleAntecedents someModule
  map (\antecedent -> (MID.Library antecedent, someModule)) antecedents

newtype CAxis = CAxis
  { cacheMapRef :: IORef STL.ShiftMap
  }

newCAxis :: IO CAxis
newCAxis = do
  cacheMapRef <- newIORef Map.empty
  return $ CAxis {..}

compressMap :: CAxis -> STL.ShiftMap -> [(MID.ModuleID, Module)] -> App STL.ShiftMap
compressMap axis baseMap arrowList =
  case arrowList of
    [] ->
      return Map.empty
    (from, to) : rest -> do
      restMap <- compressMap axis baseMap rest
      to' <- chase axis baseMap [] (moduleID to) to
      case Map.lookup from restMap of
        Just to''
          | moduleID to' /= moduleID to'' -> do
              raiseError' $
                "Found a non-confluent antecedent graph:\n"
                  <> MID.reify from
                  <> " ~> {"
                  <> MID.reify (moduleID to')
                  <> ", "
                  <> MID.reify (moduleID to'')
                  <> "}"
        _ ->
          return $ Map.insert from to' restMap

chase :: CAxis -> STL.ShiftMap -> [MID.ModuleID] -> MID.ModuleID -> Module -> App Module
chase axis baseMap found k i = do
  cacheMap <- liftIO $ readIORef $ cacheMapRef axis
  case Map.lookup (moduleID i) cacheMap of
    Just j ->
      return j
    Nothing -> do
      chase' axis baseMap found k i

chase' :: CAxis -> STL.ShiftMap -> [MID.ModuleID] -> MID.ModuleID -> Module -> App Module
chase' axis baseMap found k i = do
  case Map.lookup (moduleID i) baseMap of
    Nothing -> do
      liftIO $ modifyIORef' (cacheMapRef axis) $ Map.insert k i
      return i
    Just j -> do
      let j' = moduleID j
      if j' `elem` found
        then
          raiseError' $
            "Found a cycle in given antecedent graph:\n" <> showCycle (map MID.reify $ j' : found)
        else chase axis baseMap (j' : found) k j
