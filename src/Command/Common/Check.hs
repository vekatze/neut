module Command.Common.Check
  ( Handle,
    new,
    check,
    checkOrFail,
    checkSingle,
    checkAll,
    checkAllOrFail,
  )
where

import App.App (App)
import App.Error qualified as E
import App.Run (raiseErrors, runApp)
import Command.Common.Dependency qualified as Dependency
import Command.Common.Frontend qualified as Frontend
import Control.Concurrent (getNumCapabilities)
import Control.Monad
import Control.Monad.Except (MonadError (throwError))
import Control.Monad.IO.Class
import Data.List (unsnoc)
import Data.Text qualified as T
import Data.Time (UTCTime, getCurrentTime)
import Gensym.Handle qualified as Gensym
import Kernel.Common.Cache
import Kernel.Common.CreateGlobalHandle qualified as Global
import Kernel.Common.CreateLocalHandle qualified as Local
import Kernel.Common.Handle.Global.Env qualified as Env
import Kernel.Common.Handle.Global.GlobalRemark qualified as GlobalRemark
import Kernel.Common.Module (extractModule)
import Kernel.Common.Module qualified as M
import Kernel.Common.Module.GetDependency qualified as GetDependency
import Kernel.Common.Source (Source (sourceFilePath))
import Kernel.Common.Target
import Kernel.Common.TopLevelReferences (TopLevelReferences)
import Kernel.Common.Trace qualified as Trace
import Kernel.Elaborate.Elaborate qualified as Elaborate
import Kernel.Elaborate.Handle qualified as Elaborate
import Kernel.Parse.Parse qualified as Parse
import Kernel.Unravel.Unravel qualified as Unravel
import Language.WeakTerm.WeakStmt (WeakStmt)
import Logger.Debug qualified as Logger
import Logger.Log
import Logger.Log qualified as L
import Path

newtype Handle = Handle
  { globalHandle :: Global.Handle
  }

new ::
  Global.Handle ->
  Handle
new globalHandle = do
  Handle {..}

check :: Handle -> Maybe MainTarget -> App [Log]
check h mainTarget = do
  let mainModule = extractModule $ Env.getMainModule (Global.envHandle (globalHandle h))
  liftIO $ _check h WholeModule mainTarget mainModule

checkOrFail :: Handle -> Maybe MainTarget -> App [Log]
checkOrFail h mainTarget = do
  logs <- check h mainTarget
  throwIfFailure logs
  return logs

checkModule :: Handle -> Maybe MainTarget -> M.Module -> IO [Log]
checkModule h mainTarget = do
  _check h WholeModule mainTarget

checkAll :: Handle -> Maybe MainTarget -> App [Log]
checkAll h mainTarget = do
  let mainModule = extractModule $ Env.getMainModule (Global.envHandle (globalHandle h))
  unravelHandle <- liftIO $ Unravel.new (globalHandle h)
  Unravel.registerShiftMap unravelHandle
  let getDependencyHandle = GetDependency.new (Global.moduleHandle (globalHandle h)) (Global.antecedentHandle (globalHandle h))
  deps <- GetDependency.getAllDependencies getDependencyHandle mainModule
  depLogs <- fmap concat $ forM deps $ \(_, m) -> liftIO $ checkModule h Nothing m
  mainLogs <- liftIO $ checkModule h mainTarget mainModule
  return $ depLogs <> mainLogs

checkAllOrFail :: Handle -> Maybe MainTarget -> App [Log]
checkAllOrFail h mainTarget = do
  logs <- checkAll h mainTarget
  throwIfFailure logs
  return logs

throwIfFailure :: [Log] -> App ()
throwIfFailure logs = do
  when (any L.isFailure logs) $
    throwError $
      E.MakeError logs

checkSingle :: Handle -> M.Module -> Path Abs File -> App (Maybe Elaborate.Handle)
checkSingle h someModule path = do
  _check' h (SingleSource path) someModule

_check :: Handle -> Target -> Maybe MainTarget -> M.Module -> IO [Log]
_check h target mainTarget someModule = do
  collectLogs (Global.globalRemarkHandle (globalHandle h)) $ do
    startTime <- liftIO getCurrentTime
    unraveled <- Frontend.unravel (globalHandle h) someModule target
    forM_ mainTarget $ Unravel.checkTargetCapabilities (Frontend.unravelHandle unraveled) someModule
    contentSeq <- Frontend.load (globalHandle h) target unraveled
    interpretedList <- Frontend.interpret (globalHandle h) target contentSeq
    numCapabilities <- liftIO getNumCapabilities
    errors <- liftIO $ Dependency.run numCapabilities (Frontend.sourceDependencyMap unraveled) Parse.getSourcePath interpretedList $ \(gensymHandle, localHandle, (source, cacheOrContent)) -> do
      void $ checkSource h startTime gensymHandle (Frontend.traceConfig unraveled) localHandle target source cacheOrContent
    Frontend.finish (globalHandle h) target interpretedList errors

_check' :: Handle -> Target -> M.Module -> App (Maybe Elaborate.Handle)
_check' h target someModule = do
  startTime <- liftIO getCurrentTime
  unraveled <- Frontend.unravel (globalHandle h) someModule target
  contentSeq <- Frontend.load (globalHandle h) target unraveled
  interpretedList <- Frontend.interpret (globalHandle h) target contentSeq
  let traceConfig = Frontend.traceConfig unraveled
  case unsnoc interpretedList of
    Nothing ->
      return Nothing
    Just (deps, (rootGensymHandle, rootLocalHandle, (rootSource, rootCacheOrContent))) -> do
      numCapabilities <- liftIO getNumCapabilities
      errors <- liftIO $ Dependency.run numCapabilities (Frontend.sourceDependencyMap unraveled) Parse.getSourcePath deps $ \(gensymHandle, localHandle, (source, cacheOrContent)) -> do
        void $ checkSource h startTime gensymHandle traceConfig localHandle target source cacheOrContent
      raiseErrors errors
      rootElaborateHandle <- checkSource h startTime rootGensymHandle traceConfig rootLocalHandle target rootSource rootCacheOrContent
      Frontend.finish (globalHandle h) target interpretedList []
      return $ Just rootElaborateHandle

checkSource ::
  Handle ->
  UTCTime ->
  Gensym.Handle ->
  Trace.Config ->
  Local.Handle ->
  Target ->
  Source ->
  (Either DefinitionCache ([WeakStmt], TopLevelReferences), [Log]) ->
  App Elaborate.Handle
checkSource h startTime gensymHandle traceConfig localHandle target source (cacheOrStmtList, logs) = do
  elaborateHandle <- liftIO $ Elaborate.new gensymHandle (globalHandle h) traceConfig localHandle source startTime
  liftIO $
    Logger.report (Global.loggerHandle (globalHandle h)) $
      "Checking: " <> T.pack (toFilePath $ sourceFilePath source)
  void $ Elaborate.elaborate elaborateHandle target logs cacheOrStmtList
  return elaborateHandle

collectLogs :: GlobalRemark.Handle -> App () -> IO [L.Log]
collectLogs h c = do
  resultOrErr <- runApp c
  remarkList <- liftIO $ GlobalRemark.get h
  case resultOrErr of
    Left (E.MakeError logList) ->
      return $ logList ++ remarkList
    Right _ ->
      return remarkList
