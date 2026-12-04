module Command.Create.Internal
  ( Handle,
    new,
    NewModule,
    prepareNewModule,
    getNewModuleFilePath,
    createNewProject,
  )
where

import App.App (App)
import App.Run (raiseError')
import CodeParser.Parser qualified as CP
import Command.Common.SaveModule qualified as SaveModule
import Control.Comonad.Cofree
import Control.Monad
import Control.Monad.IO.Class (MonadIO (liftIO))
import Data.Maybe (fromMaybe)
import Data.Set qualified as S
import Data.Text qualified as T
import Ens.Ens qualified as E
import Kernel.Common.Allocator (defaultAllocator)
import Kernel.Common.Allocator qualified as Allocator
import Kernel.Common.Const
import Kernel.Common.Handle.Global.Path qualified as Path
import Kernel.Common.Handle.Global.Platform qualified as Platform
import Kernel.Common.Module
import Kernel.Common.Module.FromPath qualified as ModuleReflect
import Language.Common.SourceLocator qualified as SL
import Logger.Handle qualified as Logger
import Logger.Hint (internalHint)
import Logger.Print qualified as Logger
import Path
import Path.IO
import Path.Write (writeText)

data Handle = Handle
  { saveModuleHandle :: SaveModule.Handle,
    platformHandle :: Platform.Handle,
    loggerHandle :: Logger.Handle
  }

new :: SaveModule.Handle -> Logger.Handle -> Platform.Handle -> IO Handle
new saveModuleHandle loggerHandle platformHandle = do
  return $ Handle {..}

data NewModule = NewModule
  { newModuleName :: T.Text,
    newModuleRootDir :: Path Abs Dir,
    newTargetName :: T.Text,
    newEntryPoint :: SL.SourceLocator
  }

prepareNewModule :: T.Text -> Maybe T.Text -> App NewModule
prepareNewModule moduleName mTargetName = do
  let targetName = fromMaybe moduleName mTargetName
  ensureValidTargetName targetName
  currentDir <- getCurrentDir
  moduleRelDir <- case parseRelDir (T.unpack moduleName) of
    Just relDir ->
      return relDir
    Nothing ->
      raiseError' $ "Invalid module name: " <> moduleName
  mainFile <- case parseRelFile (T.unpack targetName <> sourceFileExtension) of
    Just relFile ->
      return relFile
    Nothing ->
      raiseError' $ "Invalid target name: " <> targetName
  entryPoint <- case SL.fromPath mainFile of
    Just locator ->
      return locator
    Nothing ->
      raiseError' $ "The source path `" <> targetName <> "` contains the reserved segment `this`"
  return $
    NewModule
      { newModuleName = moduleName,
        newModuleRootDir = currentDir </> moduleRelDir,
        newTargetName = targetName,
        newEntryPoint = entryPoint
      }

getNewModuleFilePath :: NewModule -> Path Abs File
getNewModuleFilePath newModule =
  newModuleRootDir newModule </> moduleFile

createNewProject :: Handle -> NewModule -> App ()
createNewProject h newModule = do
  let moduleDir = newModuleRootDir newModule
  Path.ensureNotFile "The module destination" moduleDir
  moduleDirExists <- doesDirExist moduleDir
  if moduleDirExists
    then raiseError' $ "The directory `" <> newModuleName newModule <> "` already exists"
    else do
      createdModule <- createModuleFile h newModule
      liftIO $ createMainFile createdModule
      liftIO $ Logger.printNote' (loggerHandle h) $ "Created a module: " <> newModuleName newModule

ensureValidTargetName :: T.Text -> App ()
ensureValidTargetName targetName = do
  when (T.null targetName) $ do
    raiseError' "The target name must not be empty"
  when (T.any (`S.member` CP.nonSymbolCharSet) targetName) $ do
    raiseError' $ "Invalid target name: " <> targetName

createModuleFile :: Handle -> NewModule -> App Module
createModuleFile h newModule = do
  let moduleFilePath = getNewModuleFilePath newModule
  ensureDir $ parent moduleFilePath
  SaveModule.save (saveModuleHandle h) moduleFilePath ([], (makeModuleEns newModule, []))
  createdModule <- ModuleReflect.fromFilePath moduleFilePath
  buildDir <- Platform.getBaseBuildDir (Platform.getTargetPlatform (platformHandle h)) createdModule
  ensureDir buildDir
  return createdModule

makeModuleEns :: NewModule -> E.Ens
makeModuleEns newModule = do
  let targetEns =
        E.dictFromList
          internalHint
          [ (keyMain, internalHint :< E.String (SL.getRelPathText (newEntryPoint newModule))),
            (keyAllocator, internalHint :< E.String (Allocator.toText defaultAllocator))
          ]
  E.dictFromList internalHint [(keyTarget, E.dictFromList internalHint [(newTargetName newModule, targetEns)])]

createMainFile :: Module -> IO ()
createMainFile newModule = do
  ensureDir $ getSourceDir newModule
  forM_ (getTargetPathList newModule) $ \mainFilePath -> do
    writeText mainFilePath "define main() -> unit {\n  print(\"Hello, world!\\n\");\n}\n"
