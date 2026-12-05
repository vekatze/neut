module Kernel.Parse.Interpret
  ( Handle,
    new,
    interpret,
  )
where

import App.App (App)
import Control.Monad
import Control.Monad.IO.Class
import Data.Bifunctor (first)
import Data.HashSet qualified as HS
import Gensym.Handle qualified as Gensym
import Kernel.Common.Cache qualified as Cache
import Kernel.Common.CreateGlobalHandle qualified as Global
import Kernel.Common.CreateLocalHandle qualified as Local
import Kernel.Common.Handle.Global.GlobalNameMap qualified as GlobalNameMap
import Kernel.Common.Handle.Global.ModulePath qualified as ModulePath
import Kernel.Common.Handle.Global.Path qualified as Path
import Kernel.Common.Handle.Global.UnusedTopLevelName qualified as UnusedTopLevelName
import Kernel.Common.Handle.Local.Alias qualified as Alias
import Kernel.Common.Handle.Local.Locator qualified as Locator
import Kernel.Common.Handle.Local.RawImportSummary qualified as RawImportSummary
import Kernel.Common.Handle.Local.SymLoc qualified as SymLoc
import Kernel.Common.Handle.Local.TopCandidate qualified as TopCandidate
import Kernel.Common.Handle.Local.Unused qualified as Unused
import Kernel.Common.Import
import Kernel.Common.ManageCache qualified as Cache
import Kernel.Common.Module qualified as Module
import Kernel.Common.Source qualified as Source
import Kernel.Common.Target
import Kernel.Common.TopLevelReferences (TopLevelReferences)
import Kernel.Common.VarDefKind
import Kernel.Parse.Internal.Discern qualified as Discern
import Kernel.Parse.Internal.Discern.Handle qualified as Discern
import Kernel.Parse.Internal.Handle.NameMap qualified as NameMap
import Kernel.Parse.Internal.Import qualified as Import
import Language.Common.BaseName qualified as BN
import Language.Common.ExternalName qualified as EN
import Language.Common.Ident.Reify
import Language.Common.StrictGlobalLocator qualified as SGL
import Language.RawTerm.RawStmt
import Language.WeakTerm.WeakStmt
import Logger.Hint
import Logger.Log qualified as L
import Logger.LogLevel qualified as L

data Handle = Handle
  { aliasHandle :: Alias.Handle,
    locatorHandle :: Locator.Handle,
    discernHandle :: Discern.Handle,
    pathHandle :: Path.Handle,
    importHandle :: Import.Handle,
    nameMapHandle :: NameMap.Handle,
    unusedTopLevelNameHandle :: UnusedTopLevelName.Handle,
    topLevelReferenceLog :: UnusedTopLevelName.ReferenceLog,
    globalNameMapHandle :: GlobalNameMap.Handle,
    unusedHandle :: Unused.Handle,
    symLocHandle :: SymLoc.Handle,
    topCandidateHandle :: TopCandidate.Handle,
    rawImportSummaryHandle :: RawImportSummary.Handle
  }

new ::
  Gensym.Handle ->
  Global.Handle ->
  Local.Handle ->
  Module.Module ->
  IO Handle
new gensymHandle globalHandle localHandle currentModule = do
  let unusedHandle = Local.unusedHandle localHandle
  let pathHandle = Global.pathHandle globalHandle
  let importHandle = Import.new gensymHandle globalHandle localHandle
  let globalNameMapHandle = Global.globalNameMapHandle globalHandle
  let aliasHandle = Local.aliasHandle localHandle
  let locatorHandle = Local.locatorHandle localHandle
  let tagHandle = Local.tagHandle localHandle
  let unusedTopLevelNameHandle = Global.unusedTopLevelNameHandle globalHandle
  let topLevelReferenceLog = Local.topLevelReferenceLog localHandle
  nameMapHandle <- NameMap.new globalHandle unusedHandle topLevelReferenceLog tagHandle
  let symLocHandle = Local.symLocHandle localHandle
  let topCandidateHandle = Local.topCandidateHandle localHandle
  let rawImportSummaryHandle = Local.rawImportSummaryHandle localHandle
  modulePathMap <- liftIO $ ModulePath.get $ Global.modulePathHandle globalHandle
  let discernHandle = Discern.new gensymHandle globalHandle localHandle nameMapHandle modulePathMap currentModule
  return $ Handle {..}

interpret ::
  Handle ->
  Target ->
  Source.Source ->
  Either Cache.DefinitionCache PostRawProgram ->
  App (Either Cache.DefinitionCache ([WeakStmt], TopLevelReferences), [L.Log])
interpret h t source cacheOrContent = do
  case cacheOrContent of
    Left cache -> do
      liftIO $ UnusedTopLevelName.insertReferences (unusedTopLevelNameHandle h) (Cache.topLevelReferences cache)
      return (Left cache, Cache.remarkList cache)
    Right prog -> do
      (prog', logs) <- interpret' h source prog
      localVarTree <- liftIO $ SymLoc.get (symLocHandle h)
      topCandidate <- liftIO $ TopCandidate.get (topCandidateHandle h)
      rawImportSummary <- liftIO $ RawImportSummary.get (rawImportSummaryHandle h)
      Cache.saveCompletionCache (pathHandle h) t source $
        Cache.CompletionCache
          { Cache.localVarTree = localVarTree,
            Cache.topCandidate = topCandidate,
            Cache.rawImportSummary = rawImportSummary
          }
      return (Right prog', logs)

interpret' :: Handle -> Source.Source -> PostRawProgram -> App (([WeakStmt], TopLevelReferences), [L.Log])
interpret' h currentSource (PostRawProgram m importList _ stmtList) = do
  Import.interpretImport (importHandle h) m currentSource importList >>= activateImport h m currentSource
  stmtList'' <- Discern.discernStmtList (discernHandle h) stmtList
  NameMap.reportMissingDefinitions (Discern.nameMapHandle (discernHandle h))
  topLevelReferences <-
    liftIO $
      UnusedTopLevelName.getReferences (topLevelReferenceLog h)
        >>= UnusedTopLevelName.addConstructorOwners (unusedTopLevelNameHandle h)
  liftIO $ UnusedTopLevelName.insertReferences (unusedTopLevelNameHandle h) topLevelReferences
  logs1 <- liftIO $ registerUnusedVariableRemarks h
  logs2 <- liftIO $ registerUnusedGlobalLocatorRemarks h
  logs3 <- liftIO $ registerUnusedImportAliasRemarks h
  logs4 <- liftIO $ registerUnusedStaticFileRemarks h
  logs5 <- liftIO $ registerUnusedForeignRemarks h
  logs6 <- liftIO $ registerRedundantImportRemarks h
  return ((stmtList'', topLevelReferences), logs1 ++ logs2 ++ logs3 ++ logs4 ++ logs5 ++ logs6)

activateImport :: Handle -> Hint -> Source.Source -> [ImportItem] -> App ()
activateImport h m currentSource sourceInfoList = do
  liftIO $ Locator.setConditionalSources (locatorHandle h) $ conditionalSourceSet sourceInfoList
  forM_ sourceInfoList $ \importItem -> do
    case importItem of
      ImportItem liveness source importUseList -> do
        let path = Source.sourceFilePath source
        namesInSource <- GlobalNameMap.lookupOrCritical (globalNameMapHandle h) m path
        if Import.isLive (importHandle h) liveness
          then do
            liftIO $ NameMap.activateTopLevelNames (nameMapHandle h) namesInSource
            forM_ importUseList $ \importUse ->
              Alias.activateImportUse (aliasHandle h) currentSource namesInSource importUse
          else forM_ importUseList $ \importUse ->
            Alias.ensureImportUseIsAvailable currentSource namesInSource importUse
      StaticFileKey pathList -> do
        forM_ pathList $ \(key, (mKey, path)) ->
          Locator.activateStaticFile (locatorHandle h) mKey key path

conditionalSourceSet :: [ImportItem] -> HS.HashSet SGL.StrictGlobalLocator
conditionalSourceSet sourceInfoList = do
  let locatorsWhere p =
        HS.fromList
          [ sgl
            | ImportItem liveness _ importUseList <- sourceInfoList,
              p liveness,
              ImportUse _ sgl _ <- importUseList
          ]
  HS.difference (locatorsWhere (not . isUnconditional)) (locatorsWhere isUnconditional)

registerUnusedVariableRemarks :: Handle -> IO [L.Log]
registerUnusedVariableRemarks h = do
  unusedVars <- Unused.getVariable (unusedHandle h)
  return $ flip map unusedVars $ \(mx, x, k) ->
    case k of
      Normal ->
        L.newLog mx L.Warning $
          "Defined but not used: `" <> toText x <> "`"
      Borrowed ->
        L.newLog mx L.Warning $
          "Borrowed but not used: `" <> toText x <> "`"
      Relayed ->
        L.newLog mx L.Warning $
          "Relayed but not used: `" <> toText x <> "`"

registerUnusedGlobalLocatorRemarks :: Handle -> IO [L.Log]
registerUnusedGlobalLocatorRemarks h = do
  unusedGlobalLocatorMap <- Unused.getGlobalLocator (unusedHandle h)
  let unusedGlobalLocators = concatMap snd unusedGlobalLocatorMap
  return $ flip map unusedGlobalLocators $ \(m, locatorText) ->
    L.newLog m L.Warning $
      "Imported but not used: `" <> locatorText <> "`"

registerUnusedImportAliasRemarks :: Handle -> IO [L.Log]
registerUnusedImportAliasRemarks h = do
  unusedImportAliases <- Unused.getImportAliases (unusedHandle h)
  return $ flip map unusedImportAliases $ \(importAlias, m) ->
    L.newLog m L.Warning $
      "Imported but not used: `" <> BN.reify importAlias <> "`"

registerRedundantImportRemarks :: Handle -> IO [L.Log]
registerRedundantImportRemarks h = do
  redundantGlobalLocators <- Unused.getRedundantGlobalLocators (unusedHandle h)
  redundantImportAliases <- Unused.getRedundantImportAliases (unusedHandle h)
  let redundantNames = redundantGlobalLocators ++ map (first BN.reify) redundantImportAliases
  return $ flip map redundantNames $ \(name, m) ->
    L.newLog m L.Warning $
      "Already imported by a preset: `" <> name <> "`"

registerUnusedStaticFileRemarks :: Handle -> IO [L.Log]
registerUnusedStaticFileRemarks h = do
  unusedStaticFiles <- Unused.getStaticFile (unusedHandle h)
  return $ flip map unusedStaticFiles $ \(k, m) ->
    L.newLog m L.Warning $
      "Imported but not used: `" <> k <> "`"

registerUnusedForeignRemarks :: Handle -> IO [L.Log]
registerUnusedForeignRemarks h = do
  unusedForeigns <- Unused.getForeign (unusedHandle h)
  return $ flip map unusedForeigns $ \(name, m) ->
    L.newLog m L.Warning $
      "Declared but not used: `" <> EN.reify name <> "`"
