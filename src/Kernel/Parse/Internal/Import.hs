module Kernel.Parse.Internal.Import
  ( Handle,
    new,
    isLive,
    interpretImport,
  )
where

import App.App (App)
import App.Run (raiseError)
import Control.Monad
import Control.Monad.Except (liftEither)
import Control.Monad.IO.Class
import Data.HashMap.Strict qualified as Map
import Data.HashSet qualified as HS
import Data.IORef (IORef, atomicModifyIORef', readIORef)
import Data.Maybe (mapMaybe)
import Data.Set qualified as S
import Data.Text qualified as T
import Gensym.Handle qualified as Gensym
import Kernel.Common.Capability qualified as Capability
import Kernel.Common.Const
import Kernel.Common.CreateGlobalHandle qualified as Global
import Kernel.Common.CreateLocalHandle qualified as Local
import Kernel.Common.Handle.Global.GlobalNameMap qualified as GlobalNameMap
import Kernel.Common.Handle.Global.Module qualified as Module
import Kernel.Common.Handle.Global.Platform qualified as Platform
import Kernel.Common.Handle.Global.UnusedTopLevelName qualified as UnusedTopLevelName
import Kernel.Common.Handle.Local.Alias qualified as Alias
import Kernel.Common.Handle.Local.BranchAgreement qualified as BranchAgreement
import Kernel.Common.Handle.Local.Locator qualified as Locator
import Kernel.Common.Handle.Local.RawImportSummary qualified as RawImportSummary
import Kernel.Common.Handle.Local.Tag qualified as Tag
import Kernel.Common.Handle.Local.Unused qualified as Unused
import Kernel.Common.Import (ImportItem (..), Liveness)
import Kernel.Common.Import qualified as I
import Kernel.Common.Module
import Kernel.Common.Module.GetEnabledPreset qualified as GetEnabledPreset
import Kernel.Common.Module.GetModule qualified as GetModule
import Kernel.Common.Source qualified as Source
import Kernel.Common.Source.ShiftToLatest qualified as STL
import Language.Common.BaseName qualified as BN
import Language.Common.BodyPath qualified as BP
import Language.Common.Const (doubleColon)
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.GlobalLocator qualified as GL
import Language.Common.ModuleID (ModuleID)
import Language.Common.SourceLocator qualified as SL
import Language.Common.SourcePrefix qualified as SP
import Language.Common.StrictGlobalLocator qualified as SGL
import Language.RawTerm.Name (isConsName)
import Language.RawTerm.RawStmt
import Logger.Hint
import Path
import SyntaxTree.C
import SyntaxTree.Series qualified as SE

type LocatorText =
  T.Text

type PresetBindingSet =
  HS.HashSet (BN.BaseName, DD.DefiniteDescription)

type RedundantAliasSet =
  HS.HashSet BN.BaseName

type PresetLocatorSet =
  HS.HashSet SGL.StrictGlobalLocator

data Handle = Handle
  { unusedHandle :: Unused.Handle,
    getEnabledPresetHandle :: GetEnabledPreset.Handle,
    shiftToLatestHandle :: STL.Handle,
    locatorHandle :: Locator.Handle,
    aliasHandle :: Alias.Handle,
    gensymHandle :: Gensym.Handle,
    rawImportSummaryHandle :: RawImportSummary.Handle,
    moduleHandle :: Module.Handle,
    globalNameMapHandle :: GlobalNameMap.Handle,
    tagHandle :: Tag.Handle,
    platformHandle :: Platform.Handle,
    topLevelReferenceLog :: UnusedTopLevelName.ReferenceLog,
    targetCapabilities :: S.Set Capability.Capability,
    branchAgreementHandle :: BranchAgreement.Handle,
    presetCacheRef :: IORef (Map.HashMap ModuleID [ImportItem])
  }

new ::
  Gensym.Handle ->
  Global.Handle ->
  Local.Handle ->
  Handle
new gensymHandle globalHandle@(Global.Handle {..}) (Local.Handle {..}) = do
  let getEnabledPresetHandle = GetEnabledPreset.new globalHandle
  let shiftToLatestHandle = STL.new antecedentHandle
  let targetCapabilities = Capability.providedBy (Platform.getTargetPlatform platformHandle)
  Handle {..}

isLive :: Handle -> Liveness -> Bool
isLive h =
  I.isLiveIn (targetCapabilities h)

interpretImport :: Handle -> Hint -> Source.Source -> [(RawImport, C)] -> App [ImportItem]
interpretImport h m currentSource importList = do
  presetImportList <- interpretPreset h m (Source.sourceModule currentSource)
  let (importList'@((RawImport _ _ importItemList _)), _) = mergeImportList m importList
  if SE.isEmpty importItemList
    then return presetImportList
    else do
      liftIO $ RawImportSummary.set (rawImportSummaryHandle h) importList'
      let items = SE.extract importItemList
      mapM_ (ensureConditionalImportConsistency False) items
      let presetBindings = getPresetBindings presetImportList
      let presetLocators = getPresetLocators presetImportList
      importItemList' <- fmap concat $ forM items $ \item -> do
        redundantAliases <- getRedundantAliases h presetBindings item
        interpretRawImportItem h presetLocators redundantAliases currentSource I.everywhere item
      return $ presetImportList ++ importItemList'

getPresetBindings :: [ImportItem] -> PresetBindingSet
getPresetBindings presetImportList =
  HS.fromList $ concatMap getImportItemBindings presetImportList

getPresetLocators :: [ImportItem] -> PresetLocatorSet
getPresetLocators presetImportList =
  HS.fromList $ flip concatMap presetImportList $ \item ->
    case item of
      ImportItem _ _ importUseList ->
        map (\(I.ImportUse _ sgl _) -> sgl) importUseList
      StaticFileKey {} ->
        []

getImportItemBindings :: ImportItem -> [(BN.BaseName, DD.DefiniteDescription)]
getImportItemBindings item =
  case item of
    ImportItem _ _ importUseList ->
      flip concatMap importUseList $ \(I.ImportUse _ sgl entries) ->
        flip mapMaybe entries $ \entry ->
          case entry of
            I.ImportedName _ bp explicitAliasOrNone -> do
              let importAlias = maybe (BP.baseName bp) snd explicitAliasOrNone
              Just (importAlias, DD.new sgl bp)
            I.NamespaceView {} ->
              Nothing
    StaticFileKey {} ->
      []

getRedundantAliases :: Handle -> PresetBindingSet -> RawImportItem -> App RedundantAliasSet
getRedundantAliases h presetBindings rawImportItem = do
  case rawImportItem of
    RawImportItem mItem (locatorText, _) entrySeries -> do
      sgl <- resolveLocator h mItem locatorText
      return $ HS.fromList $ flip mapMaybe (SE.extract entrySeries) $ \entry ->
        case entry of
          RawImportName _ bp asClauseOrNone -> do
            let importAlias = importEntryAlias bp asClauseOrNone
            if HS.member (importAlias, DD.new sgl bp) presetBindings
              then Just importAlias
              else Nothing
          RawImportWildcard {} ->
            Nothing
    RawStaticFileKey {} ->
      return HS.empty
    RawConditionalImport _ _ _ (thenSeries, _) _ elseSeries -> do
      thenAliases <- HS.unions <$> mapM (getRedundantAliases h presetBindings) (SE.extract thenSeries)
      elseAliases <- HS.unions <$> mapM (getRedundantAliases h presetBindings) (SE.extract elseSeries)
      return $ HS.intersection thenAliases elseAliases

interpretRawImportItem ::
  Handle ->
  PresetLocatorSet ->
  RedundantAliasSet ->
  Source.Source ->
  Liveness ->
  RawImportItem ->
  App [ImportItem]
interpretRawImportItem h presetLocators redundantAliases currentSource liveness rawImportItem = do
  case rawImportItem of
    RawImportItem mItem (locatorText, _) entrySeries -> do
      let entries = map interpretRawEntry $ SE.extract entrySeries
      let mustUpdateTag = isLive h liveness
      sgl <- resolveLocator h mItem locatorText
      when mustUpdateTag $ do
        insertImportUsage h presetLocators redundantAliases mItem locatorText sgl entries
      interpretImportItem h liveness mustUpdateTag mItem sgl locatorText entries
    RawStaticFileKey _ _ keys -> do
      interpretImportItemStaticFile h (Source.sourceModule currentSource) $ SE.extract keys
    RawConditionalImport _ _ (mCapability, capabilityText, _) (thenSeries, _) _ elseSeries -> do
      capability <- interpretCapability mCapability capabilityText
      recordBranchAgreement h (SE.extract thenSeries) (SE.extract elseSeries)
      let thenLiveness = I.whereProvided capability liveness
      let elseLiveness = I.whereNotProvided capability liveness
      thenItems <- concat <$> mapM (interpretRawImportItem h presetLocators redundantAliases currentSource thenLiveness) (SE.extract thenSeries)
      elseItems <- concat <$> mapM (interpretRawImportItem h presetLocators redundantAliases currentSource elseLiveness) (SE.extract elseSeries)
      return $ thenItems ++ elseItems

recordBranchAgreement :: Handle -> [RawImportItem] -> [RawImportItem] -> App ()
recordBranchAgreement h thenList elseList = do
  thenMap <- branchNameMap h thenList
  elseMap <- branchNameMap h elseList
  forM_ (Map.toList thenMap) $ \(name, (thenHint, thenDD)) ->
    case Map.lookup name elseMap of
      Nothing ->
        return ()
      Just (elseHint, elseDD) ->
        liftIO $
          BranchAgreement.insert (branchAgreementHandle h) $
            BranchAgreement.Obligation
              { BranchAgreement.thenHint = thenHint,
                BranchAgreement.thenName = thenDD,
                BranchAgreement.elseHint = elseHint,
                BranchAgreement.elseName = elseDD
              }

branchNameMap :: Handle -> [RawImportItem] -> App (Map.HashMap T.Text (Hint, DD.DefiniteDescription))
branchNameMap h itemList = do
  fmap (Map.fromList . concat) $ forM itemList $ \item ->
    case item of
      RawImportItem mItem (locatorText, _) entrySeries -> do
        sgl <- resolveLocator h mItem locatorText
        return $ flip mapMaybe (SE.extract entrySeries) $ \entry ->
          case entry of
            RawImportName mEntry bp asClauseOrNone -> do
              let name = maybe (BP.reify bp) (\(RawAsClause _ _ _ alias) -> BN.reify alias) asClauseOrNone
              Just (name, (mEntry, DD.new sgl bp))
            RawImportWildcard {} ->
              Nothing
      RawStaticFileKey {} ->
        return []
      RawConditionalImport _ _ _ (thenSeries, _) _ _ ->
        Map.toList <$> branchNameMap h (SE.extract thenSeries)

ensureConditionalImportConsistency :: Bool -> RawImportItem -> App ()
ensureConditionalImportConsistency isInBranch rawImportItem = do
  case rawImportItem of
    RawImportItem mItem _ entries ->
      when isInBranch $
        case SE.extract entries of
          [] ->
            raiseError mItem "An item of a conditional import must list the names it supplies"
          entryList ->
            mapM_ ensureBranchEntryHasType entryList
    RawStaticFileKey mItem _ _ ->
      when isInBranch $
        raiseError mItem "A static file cannot be supplied by a conditional import"
    RawConditionalImport _ _ (mCapability, _, _) (thenSeries, _) _ elseSeries -> do
      let thenList = SE.extract thenSeries
      let elseList = SE.extract elseSeries
      mapM_ (ensureConditionalImportConsistency True) thenList
      mapM_ (ensureConditionalImportConsistency True) elseList
      ensureSameBoundNames mCapability thenList elseList

ensureBranchEntryHasType :: RawImportEntry -> App ()
ensureBranchEntryHasType entry =
  case entry of
    RawImportName {} ->
      return ()
    RawImportWildcard m (RawAsClause _ _ _ importAlias) ->
      raiseError m $
        "A name without a type cannot be supplied by a conditional import: `" <> BN.reify importAlias <> "`"

interpretCapability :: Hint -> T.Text -> App Capability.Capability
interpretCapability m name = do
  case Capability.reflect name of
    Just capability ->
      return capability
    Nothing ->
      raiseError m $ "No such capability exists: `" <> name <> "`"

ensureSameBoundNames :: Hint -> [RawImportItem] -> [RawImportItem] -> App ()
ensureSameBoundNames m thenList elseList = do
  let thenNames = S.fromList $ concatMap boundNameList thenList
  let elseNames = S.fromList $ concatMap boundNameList elseList
  let onlyInThen = S.difference thenNames elseNames
  let onlyInElse = S.difference elseNames thenNames
  unless (S.null onlyInThen && S.null onlyInElse) $ do
    raiseError m $
      "The two branches of this import must supply the same names"
        <> renderNameDifference "only in `if`" onlyInThen
        <> renderNameDifference "only in `else`" onlyInElse

renderNameDifference :: T.Text -> S.Set T.Text -> T.Text
renderNameDifference label nameSet =
  if S.null nameSet
    then ""
    else "\n" <> label <> ": " <> T.intercalate ", " (S.toList nameSet)

interpretImportItemStaticFile ::
  Handle ->
  Module ->
  [(Hint, T.Text)] ->
  App [ImportItem]
interpretImportItemStaticFile h currentModule keyList = do
  currentModule' <- STL.shiftToLatestModule (shiftToLatestHandle h) currentModule
  let moduleRootDir = getModuleRootDir currentModule'
  pathList <- forM keyList $ \(mKey, key) -> do
    case Map.lookup key (moduleStaticFiles currentModule') of
      Just (_, path) -> do
        let fullPath = moduleRootDir </> path
        liftIO $ Tag.insertStaticFile (tagHandle h) mKey key (newSourceHint fullPath)
        liftIO $ Unused.insertStaticFile (unusedHandle h) key mKey
        return (key, (mKey, fullPath))
      Nothing ->
        raiseError mKey $ "No such static file is defined: " <> key
  return [StaticFileKey pathList]

interpretRawEntry :: RawImportEntry -> I.ImportedEntry
interpretRawEntry entry =
  case entry of
    RawImportName m bp Nothing ->
      I.ImportedName m bp Nothing
    RawImportName m bp (Just (RawAsClause _ _ mAs importAlias)) ->
      I.ImportedName m bp $ Just (mAs, importAlias)
    RawImportWildcard _ (RawAsClause _ _ mAs importAlias) ->
      I.NamespaceView mAs importAlias

resolveLocator :: Handle -> Hint -> LocatorText -> App SGL.StrictGlobalLocator
resolveLocator h m locatorText = do
  gl <- liftEither $ GL.reflect m locatorText
  Alias.resolveAlias (aliasHandle h) m gl

insertImportUsage ::
  Handle ->
  PresetLocatorSet ->
  RedundantAliasSet ->
  Hint ->
  LocatorText ->
  SGL.StrictGlobalLocator ->
  [I.ImportedEntry] ->
  App ()
insertImportUsage h presetLocators redundantAliases m locatorText sgl entries = do
  if HS.member sgl presetLocators
    then do
      liftIO $ Unused.insertPresetLocator (unusedHandle h) locatorText
      when (null entries) $ do
        liftIO $ Unused.insertRedundantGlobalLocator (unusedHandle h) locatorText m
    else do
      liftIO $ Unused.insertGlobalLocator (unusedHandle h) (SGL.reify sgl) m locatorText
  forM_ entries $ \entry ->
    case entry of
      I.ImportedName mImportedName bp explicitAliasOrNone -> do
        let (mImportAlias, importAlias) = maybe (mImportedName, BP.baseName bp) id explicitAliasOrNone
        if HS.member importAlias redundantAliases
          then liftIO $ Unused.insertRedundantImportAlias (unusedHandle h) importAlias mImportAlias
          else liftIO $ Unused.insertImportAlias (unusedHandle h) importAlias mImportAlias
      I.NamespaceView mImportAlias importAlias ->
        liftIO $ Unused.insertImportAlias (unusedHandle h) importAlias mImportAlias

interpretImportItem ::
  Handle ->
  Liveness ->
  I.MustUpdateTag ->
  Hint ->
  SGL.StrictGlobalLocator ->
  LocatorText ->
  [I.ImportedEntry] ->
  App [ImportItem]
interpretImportItem h liveness mustUpdateTag m sgl locatorText entries = do
  forM_ entries ensureImportAliasConsistency
  unless (isLive h liveness) $ do
    forM_ entries $ \entry ->
      case entry of
        I.ImportedName _ bp _ ->
          liftIO $ UnusedTopLevelName.recordReference (topLevelReferenceLog h) Nothing (DD.new sgl bp)
        I.NamespaceView {} ->
          return ()
  source <- getSource h mustUpdateTag m sgl locatorText
  return [ImportItem liveness source [I.ImportUse mustUpdateTag sgl entries]]

ensureImportAliasConsistency :: I.ImportedEntry -> App ()
ensureImportAliasConsistency entry =
  case entry of
    I.ImportedName _ bp (Just (mImportAlias, importAlias))
      | isConsName (BN.reify (BP.baseName bp)) /= isConsName (BN.reify importAlias) ->
          raiseError mImportAlias $
            "The import alias `"
              <> BN.reify importAlias
              <> "` must be capitalized like `"
              <> BN.reify (BP.baseName bp)
              <> "`"
    _ ->
      return ()

getSource :: Handle -> I.MustUpdateTag -> Hint -> SGL.StrictGlobalLocator -> LocatorText -> App Source.Source
getSource h mustUpdateTag m sgl locatorText = do
  let h' = GetModule.Handle {moduleHandle = moduleHandle h}
  nextModule <- GetModule.getModule h' m (SGL.moduleID sgl) locatorText
  ensureSourceImportability h m sgl locatorText
  relPath <- addExtension sourceFileExtension $ SL.reify $ SGL.sourceLocator sgl
  let nextPath = getSourceDir nextModule </> relPath
  when mustUpdateTag $ do
    case T.splitOn doubleColon locatorText of
      [modulePathText, sourceText] -> do
        liftIO $ Tag.insertModuleFile (tagHandle h) m modulePathText (moduleLocation nextModule)
        let (line, column) = hintLocation m
        let sourceHint = m {hintLocation = (line, column + T.length modulePathText + T.length doubleColon)}
        let nextSourceHint = newSourceHint nextPath
        liftIO $ Tag.insertResolvedSourceFile (tagHandle h) sourceHint sourceText (SGL.reify sgl) nextSourceHint
      _ ->
        raiseError m $ "Invalid global locator: `" <> locatorText <> "`"
  STL.shiftToLatest
    (shiftToLatestHandle h)
    Source.Source
      { Source.sourceModule = nextModule,
        Source.sourceFilePath = nextPath,
        Source.sourceHint = Just m,
        Source.sourceImportLocator = Just locatorText
      }

ensureSourceImportability ::
  Handle ->
  Hint ->
  SGL.StrictGlobalLocator ->
  LocatorText ->
  App ()
ensureSourceImportability h m sgl locatorText = do
  let currentGlobalLocator = Locator.getCurrentGlobalLocator (locatorHandle h)
  unless (SP.canImport currentGlobalLocator sgl) $
    raiseError m $
      "The source `" <> locatorText <> "` is not visible from this source"

attachPresetHint :: Hint -> ImportItem -> ImportItem
attachPresetHint m item =
  case item of
    ImportItem liveness source uses ->
      ImportItem liveness (source {Source.sourceHint = Just m}) (map (attachPresetUseHint m) uses)
    StaticFileKey {} ->
      item

attachPresetUseHint :: Hint -> I.ImportUse -> I.ImportUse
attachPresetUseHint m (I.ImportUse mustUpdateTag sgl entries) =
  I.ImportUse mustUpdateTag sgl (map (attachPresetEntryHint m) entries)

attachPresetEntryHint :: Hint -> I.ImportedEntry -> I.ImportedEntry
attachPresetEntryHint m entry =
  case entry of
    I.ImportedName _ bp alias ->
      I.ImportedName m bp alias
    I.NamespaceView _ alias ->
      I.NamespaceView m alias

interpretPreset :: Handle -> Hint -> Module -> App [ImportItem]
interpretPreset h m currentModule = do
  ref <- liftIO $ readIORef (presetCacheRef h)
  case Map.lookup (moduleID currentModule) ref of
    Just items ->
      return $ map (attachPresetHint m) items
    Nothing -> do
      presetInfo <- GetEnabledPreset.getEnabledPreset (getEnabledPresetHandle h) currentModule
      items <- fmap concat $ forM presetInfo $ \(locatorText, presetNameList) -> do
        let entries = map (\name -> I.ImportedName m (BP.new name) Nothing) presetNameList
        sgl <- resolveLocator h m locatorText
        interpretImportItem h I.everywhere False m sgl locatorText entries
      liftIO $ atomicModifyIORef' (presetCacheRef h) $ \m' -> (Map.insert (moduleID currentModule) items m', ())
      return items
