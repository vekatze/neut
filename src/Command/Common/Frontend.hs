module Command.Common.Frontend
  ( Unraveled (..),
    Interpreted,
    unravel,
    load,
    interpret,
    finish,
  )
where

import App.App (App)
import App.Error qualified as E
import App.Run (forP, raiseErrors)
import Command.Common.ExposedName qualified as ExposedName
import Control.Monad
import Control.Monad.IO.Class
import Data.Text qualified as T
import Kernel.Common.Cache (DefinitionCache)
import Kernel.Common.CreateGlobalHandle qualified as Global
import Kernel.Common.Handle.Global.ModulePath qualified as ModulePath
import Kernel.Common.Module qualified as M
import Kernel.Common.Source (Source)
import Kernel.Common.Source qualified as Source
import Kernel.Common.SourceDependencyMap (SourceDependencyMap)
import Kernel.Common.Target
import Kernel.Common.TopLevelReferences (TopLevelReferences)
import Kernel.Common.Trace qualified as Trace
import Kernel.Load.Load qualified as Load
import Kernel.Parse.Internal.Handle.UnusedTopLevelName qualified as UnusedTopLevelName
import Kernel.Parse.Interpret qualified as Interpret
import Kernel.Parse.Parse qualified as Parse
import Kernel.Unravel.Unravel qualified as Unravel
import Language.WeakTerm.WeakStmt (WeakStmt)
import Logger.Debug qualified as Logger
import Logger.Log (Log)
import Path

data Unraveled = Unraveled
  { unravelHandle :: Unravel.Handle,
    unravelResult :: Unravel.Result,
    sourceDependencyMap :: SourceDependencyMap,
    traceConfig :: Trace.Config
  }

type Interpreted =
  Parse.SourceUnit (Either DefinitionCache ([WeakStmt], TopLevelReferences), [Log])

unravel :: Global.Handle -> M.Module -> Target -> App Unraveled
unravel h someModule target = do
  unravelHandle <- liftIO $ Unravel.new h
  unravelResult <- Unravel.unravel unravelHandle someModule target
  sourceDependencyMap <- liftIO $ Unravel.getSourceDependencyMap unravelHandle (Unravel.resultSourceList unravelResult)
  traceConfig <- Trace.newFromConsole $ Global.consoleHandle h
  return Unraveled {..}

load :: Global.Handle -> Target -> Unraveled -> App [(Source, Either DefinitionCache T.Text)]
load h target unraveled = do
  let isTraceEnabled = Trace.isEnabled (traceConfig unraveled)
  Load.load (Load.new h) isTraceEnabled target (Unravel.resultSourceList (unravelResult unraveled))

interpret :: Global.Handle -> Target -> [(Source, Either DefinitionCache T.Text)] -> App [Interpreted]
interpret h target contentSeq = do
  cacheOrProgList <- Parse.parse h contentSeq
  forP cacheOrProgList $ \(gensymHandle, localHandle, (source, cacheOrProg)) -> do
    liftIO $
      Logger.report (Global.loggerHandle h) $
        "Interpreting: " <> T.pack (toFilePath $ Source.sourceFilePath source)
    interpretHandle <- liftIO $ Interpret.new gensymHandle h localHandle (Source.sourceModule source)
    item <- Interpret.interpret interpretHandle target source cacheOrProg
    return (gensymHandle, localHandle, (source, item))

finish :: Global.Handle -> Target -> [Interpreted] -> [E.Error] -> App ()
finish h target interpretedList errors = do
  modulePathMap <- liftIO $ ModulePath.get $ Global.modulePathHandle h
  raiseErrors $ errors ++ ExposedName.findConflicts modulePathMap interpretedList
  when (shouldRegisterUnusedTopLevelNameRemarks target) $
    liftIO $
      UnusedTopLevelName.registerRemarks
        (Global.modulePathHandle h)
        (Global.globalRemarkHandle h)
        (Global.unusedTopLevelNameHandle h)

shouldRegisterUnusedTopLevelNameRemarks :: Target -> Bool
shouldRegisterUnusedTopLevelNameRemarks target = do
  case target of
    WholeModule {} ->
      True
    SingleSource {} ->
      False
    Main {} ->
      False
