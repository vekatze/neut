module Kernel.Common.Handle.Global.Env
  ( Handle (..),
    new,
    getMainModule,
    getMainTarget,
    getMainModuleDir,
    ensureNotInDependencyDir,
    getMainDefiniteDescriptionByTarget,
    getAllocatorByTarget,
  )
where

import App.App (App)
import App.Error qualified as E
import App.Run (raiseCritical', raiseError', runApp)
import Data.HashMap.Strict qualified as Map
import Data.Text qualified as T
import Kernel.Common.Allocator (Allocator)
import Kernel.Common.Handle.Global.Reuse qualified as Reuse
import Kernel.Common.Module
import Kernel.Common.Module qualified as Module
import Kernel.Common.Module.FindModuleFile (getCurrentModuleFilePath)
import Kernel.Common.Module.FromPath qualified as ModuleReflect
import Kernel.Common.Target qualified as Target
import Kernel.Common.TargetConfig qualified as TC
import Language.Common.BaseName qualified as BN
import Language.Common.BodyPath qualified as BP
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.ModuleID qualified as MID
import Language.Common.SourceLocator qualified as SL
import Language.Common.StrictGlobalLocator qualified as SGL
import Path

newtype Handle = Handle
  { _mainModule :: MainModule
  }

getMainModule :: Handle -> MainModule
getMainModule =
  _mainModule

getMainTarget :: Handle -> TargetName -> App Target.MainTarget
getMainTarget h targetName = do
  case getTarget (extractModule $ getMainModule h) targetName of
    Just target ->
      return target
    Nothing ->
      raiseError' $ "No such target exists: " <> targetName

getMainModuleDir :: Handle -> FilePath
getMainModuleDir h =
  toFilePath $ getModuleRootDir $ extractModule $ getMainModule h

ensureNotInDependencyDir :: Handle -> App ()
ensureNotInDependencyDir h = do
  case moduleID (extractModule $ getMainModule h) of
    MID.Library _ ->
      raiseError' "This command cannot be used under a dependency directory"
    _ ->
      return ()

new :: Reuse.Handle -> Maybe (Path Abs File) -> IO (Either E.Error Handle)
new reuseHandle moduleFilePathOrNone = do
  runApp $ do
    moduleFilePath <- maybe getCurrentModuleFilePath return moduleFilePathOrNone
    _mainModule <-
      MainModule <$> Reuse.rememberModule reuseHandle moduleFilePath (ModuleReflect.fromFilePath moduleFilePath)
    return $ Handle {..}

getMainDefiniteDescriptionByTarget :: Handle -> Target.MainTarget -> App DD.DefiniteDescription
getMainDefiniteDescriptionByTarget h targetOrZen = do
  let mainModule = extractModule $ getMainModule h
  case targetOrZen of
    Target.Named target _ -> do
      case Map.lookup target (Module.moduleTarget mainModule) of
        Nothing ->
          raiseError' $ "No such target is defined: " <> target
        Just targetDefinition -> do
          relPathToDD (SL.reify $ Target.entryPoint targetDefinition) BN.mainName
    Target.Zen path _ -> do
      relPath <- Module.getRelPathFromSourceDir mainModule path
      relPathToDD relPath BN.zenName

getAllocatorByTarget :: Target.Target -> App Allocator
getAllocatorByTarget target =
  case target of
    Target.WholeModule {} ->
      raiseCritical' "Kernel.Common.Handle.Global.Env.getAllocatorByTarget: unexpected whole-module target"
    Target.SingleSource {} ->
      raiseCritical' "Kernel.Common.Handle.Global.Env.getAllocatorByTarget: unexpected single-source target"
    Target.Main mainTarget ->
      return $ TC.allocator $ Target.getTargetConfig mainTarget

relPathToDD :: Path Rel File -> BN.BaseName -> App DD.DefiniteDescription
relPathToDD relPath baseName = do
  relPath' <- removeExtension relPath
  sourceLocator <- case SL.fromPath relPath' of
    Just locator ->
      return locator
    Nothing ->
      raiseError' $ "The source path `" <> T.pack (toFilePath relPath) <> "` contains the reserved segment `this`"
  let sgl = SGL.new MID.Main sourceLocator
  let bp = BP.new baseName
  return $ DD.new sgl bp

removeExtension :: Path a File -> App (Path a File)
removeExtension path =
  case splitExtension path of
    Just (path', _) ->
      return path'
    Nothing ->
      raiseError' $ "File extension is missing in `" <> T.pack (toFilePath path) <> "`"
