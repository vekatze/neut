module Kernel.Common.Handle.Global.Module
  ( Handle (..),
    new,
    readModule,
    getModuleFilePath,
    getModuleDirByID,
    getOwnedDependencyDir,
    getModuleCacheMap,
    getCoreModuleURL,
    getCoreModuleDigest,
    insertToModuleCacheMap,
    sourceFromPath,
    getAllSourcePathInModule,
    getAllSourceInModule,
  )
where

import App.App (App)
import App.Run (raiseError, raiseError')
import Control.Monad
import Control.Monad.IO.Class
import Data.HashMap.Strict qualified as Map
import Data.IORef
import Data.Text qualified as T
import Kernel.Common.Const
import Kernel.Common.Handle.Global.Reuse qualified as Reuse
import Kernel.Common.Module
import Kernel.Common.Module.FromPath qualified as ModuleReflect
import Kernel.Common.ModuleURL
import Kernel.Common.Source qualified as Source
import Language.Common.ModuleDigest
import Language.Common.ModuleDigest qualified as MD
import Language.Common.ModuleID qualified as MID
import Logger.Hint (newSourceHint)
import Logger.Hint qualified as H
import Path
import Path.Collect (hasExtension)
import Path.IO
import System.Environment
import System.FilePath (dropExtension, splitDirectories)

data Handle = Handle
  { _mainModule :: MainModule,
    _reuseHandle :: Reuse.Handle,
    _moduleCacheMapRef :: IORef (Map.HashMap (Path Abs File) Module),
    _moduleDirMapRef :: IORef (Map.HashMap MID.ModuleID (Path Abs Dir))
  }

new :: MainModule -> Reuse.Handle -> IO Handle
new _mainModule _reuseHandle = do
  _moduleCacheMapRef <- newIORef Map.empty
  _moduleDirMapRef <- newIORef Map.empty
  return $ Handle {..}

readModule :: Handle -> Path Abs File -> App Module
readModule h moduleFilePath =
  Reuse.rememberModule (_reuseHandle h) moduleFilePath $ ModuleReflect.fromFilePath moduleFilePath

getModuleFilePath :: Handle -> Maybe H.Hint -> MID.ModuleID -> App (Path Abs File)
getModuleFilePath h mHint moduleID = do
  moduleDir <- getModuleDirByID h mHint moduleID
  return $ moduleDir </> moduleFile

getModuleCacheMap :: Handle -> IO (Map.HashMap (Path Abs File) Module)
getModuleCacheMap h =
  readIORef (_moduleCacheMapRef h)

insertToModuleCacheMap :: Handle -> Path Abs File -> Module -> IO ()
insertToModuleCacheMap h k v =
  atomicModifyIORef' (_moduleCacheMapRef h) (\mp -> (Map.insert k v mp, ()))

getModuleDirByID :: Handle -> Maybe H.Hint -> MID.ModuleID -> App (Path Abs Dir)
getModuleDirByID h mHint moduleID = do
  let mainModule = extractModule $ _mainModule h
  case moduleID of
    MID.Base -> do
      let message = "The base module cannot be used here"
      case mHint of
        Just hint ->
          raiseError hint message
        Nothing ->
          raiseError' message
    MID.Main ->
      return $ getModuleRootDir mainModule
    MID.Library (MD.ModuleDigest digest) -> do
      moduleDirMap <- liftIO $ readIORef (_moduleDirMapRef h)
      case Map.lookup moduleID moduleDirMap of
        Just moduleDir ->
          return moduleDir
        Nothing -> do
          dependencyDir <- getDependencyDirPath mainModule
          moduleDir <- resolveDir dependencyDir $ T.unpack digest
          liftIO $ atomicModifyIORef' (_moduleDirMapRef h) (\mp -> (Map.insert moduleID moduleDir mp, ()))
          return moduleDir

getCoreModuleURL :: App ModuleURL
getCoreModuleURL = do
  mCoreModuleURL <- liftIO $ lookupEnv envVarCoreModuleURL
  case mCoreModuleURL of
    Just coreModuleURL ->
      return $ ModuleURL $ T.pack coreModuleURL
    Nothing ->
      raiseError' $ "The URL of the core module is not specified; set it via " <> T.pack envVarCoreModuleURL

getCoreModuleDigest :: App ModuleDigest
getCoreModuleDigest = do
  mCoreModuleDigest <- liftIO $ lookupEnv envVarCoreModuleDigest
  case mCoreModuleDigest of
    Just coreModuleDigest ->
      return $ ModuleDigest $ T.pack coreModuleDigest
    Nothing ->
      raiseError' $ "The digest of the core module is not specified; set it via " <> T.pack envVarCoreModuleDigest

sourceFromPath :: Module -> Path Abs File -> App Source.Source
sourceFromPath someModule path = do
  ensureFileModuleSanity path someModule
  return $
    Source.Source
      { Source.sourceModule = someModule,
        Source.sourceFilePath = path,
        Source.sourceHint = Nothing,
        Source.sourceImportLocator = Nothing
      }

ensureFileModuleSanity :: Path Abs File -> Module -> App ()
ensureFileModuleSanity filePath someModule = do
  case stripProperPrefix (getSourceDir someModule) filePath of
    Nothing -> do
      raiseError' $
        "The file `"
          <> T.pack (toFilePath filePath)
          <> "` is not in the source directory of current module"
    Just path -> do
      let sourceHint = newSourceHint $ getSourceDir someModule </> path
      let srcDir = moduleSourceDir someModule
      let dirList = dropLast $ splitDirectories $ toFilePath path
      forM_ dirList $ \dir -> do
        when ('.' `elem` dir) $ do
          let errPath = srcDir </> parent path
          raiseError sourceHint $
            "Directory names in "
              <> T.pack (show srcDir)
              <> " must not contain dots, but found: "
              <> T.pack (show errPath)
      when ('.' `elem` dropExtension (toFilePath (filename path))) $ do
        raiseError sourceHint $
          "File names in "
            <> T.pack (show srcDir)
            <> " must not contain dots, but found: "
            <> T.pack (show (srcDir </> path))

getAllSourcePathInModule :: Module -> App [Path Abs File]
getAllSourcePathInModule someModule = do
  (_, filePathList) <- listDirRecur (getSourceDir someModule)
  return $ filter (hasExtension sourceFileExtension) filePathList

dropLast :: [a] -> [a]
dropLast xs =
  take (length xs - 1) xs

getAllSourceInModule :: Module -> App [Source.Source]
getAllSourceInModule someModule = do
  sourcePathList <- getAllSourcePathInModule someModule
  mapM (sourceFromPath someModule) sourcePathList

getDependencyDirPath :: Module -> App (Path Abs Dir)
getDependencyDirPath someModule = do
  case getOwnedDependencyDir someModule of
    Just dependencyDir ->
      returnDirectory dependencyDir
    Nothing ->
      returnDirectory $ parent $ getModuleRootDir someModule

getOwnedDependencyDir :: Module -> Maybe (Path Abs Dir)
getOwnedDependencyDir someModule = do
  case moduleID someModule of
    MID.Library _ ->
      Nothing
    _ -> do
      Just $ getModuleRootDir someModule </> moduleCacheDir someModule </> $(mkRelDir "dependency")

returnDirectory :: Path Abs Dir -> App (Path Abs Dir)
returnDirectory path =
  ensureDir path >> return path
