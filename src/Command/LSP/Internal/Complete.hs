module Command.LSP.Internal.Complete
  ( Handle,
    new,
    complete,
  )
where

import App.App (App)
import App.Run (forP, liftMaybe, runApp)
import CodeParser.Parser (nonSymbolCharSet)
import Command.LSP.Internal.GetAllCachesInModule qualified as GAC
import Command.LSP.Internal.Source.Reflect qualified as SourceReflect
import Control.Lens ((^.))
import Control.Monad
import Control.Monad.Except (liftEither)
import Control.Monad.Trans
import Data.Bifunctor (second)
import Data.Containers.ListUtils (nubOrd)
import Data.HashMap.Strict qualified as Map
import Data.List (sort, (!?))
import Data.List.NonEmpty qualified as NE
import Data.Maybe (catMaybes)
import Data.Set qualified as S
import Data.Text qualified as T
import Kernel.Common.Cache qualified as Cache
import Kernel.Common.Const (sourceFileExtension)
import Kernel.Common.CreateGlobalHandle qualified as Global
import Kernel.Common.CreateLocalHandle qualified as Local
import Kernel.Common.Handle.Global.Antecedent qualified as Antecedent
import Kernel.Common.Handle.Global.Path qualified as Path
import Kernel.Common.Handle.Local.Alias qualified as Alias
import Kernel.Common.Handle.Local.Locator qualified as Locator
import Kernel.Common.LocalVarTree qualified as LVT
import Kernel.Common.ManageCache qualified as Cache
import Kernel.Common.Module
import Kernel.Common.Module.GetDependency qualified as GetDependency
import Kernel.Common.Module.GetModule qualified as GetModule
import Kernel.Common.RawImportSummary
import Kernel.Common.Source
import Kernel.Common.Source.ShiftToLatest qualified as STL
import Kernel.Common.Target
import Kernel.Common.TopCandidate
import Kernel.Unravel.Unravel qualified as Unravel
import Language.Common.Availability qualified as AV
import Language.Common.BaseName qualified as BN
import Language.Common.Const (doubleColon, nsSep)
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.GlobalLocator qualified as GL
import Language.Common.Ident.Reify qualified as Ident
import Language.Common.ModuleAlias qualified as MA
import Language.Common.ModuleID qualified as MID
import Language.Common.SourceLocator qualified as SL
import Language.Common.SourcePrefix qualified as SP
import Language.Common.StrictGlobalLocator qualified as SGL
import Language.LSP.Protocol.Lens qualified as J
import Language.LSP.Protocol.Types
import Language.LSP.VFS (VirtualFile (..), virtualFileText)
import Logger.Hint
import Path (addExtension, (</>))

data Handle = Handle
  { globalHandle :: Global.Handle,
    unravelHandle :: Unravel.Handle,
    pathHandle :: Path.Handle,
    antecedentHandle :: Antecedent.Handle,
    getModuleHandle :: GetModule.Handle,
    getDependencyHandle :: GetDependency.Handle,
    sourceReflectHandle :: SourceReflect.Handle,
    gacHandle :: GAC.Handle
  }

new :: Global.Handle -> IO Handle
new globalHandle@(Global.Handle {..}) = do
  unravelHandle <- liftIO $ Unravel.new globalHandle
  let getModuleHandle = GetModule.new moduleHandle
  let getDependencyHandle = GetDependency.new moduleHandle antecedentHandle
  let sourceReflectHandle = SourceReflect.new globalHandle
  let gacHandle = GAC.new globalHandle
  return $ Handle {..}

complete :: Handle -> Uri -> Position -> Maybe VirtualFile -> App [CompletionItem]
complete h uri pos fileOrNone = do
  Unravel.registerShiftMap (unravelHandle h)
  pathString <- liftMaybe $ uriToFilePath uri
  currentSource <- SourceReflect.reflect (sourceReflectHandle h) pathString >>= liftMaybe
  let loc = positionToLoc pos
  allItems <- lift (runApp $ collectCompletionItems h currentSource loc) >>= liftEither
  return $ filterCompletionItems fileOrNone pos allItems

collectCompletionItems :: Handle -> Source -> Loc -> App [CompletionItem]
collectCompletionItems h currentSource loc = do
  fmap concat $ forP (itemGetterList h) $ \itemGetter -> itemGetter currentSource loc

itemGetterList :: Handle -> [Source -> Loc -> App [CompletionItem]]
itemGetterList h =
  [getLocalCompletionItems h, getGlobalCompletionItems h]

getLocalCompletionItems :: Handle -> Source -> Loc -> App [CompletionItem]
getLocalCompletionItems h source loc = do
  cachePath <- Path.getCompletionCachePath (pathHandle h) WholeModule source
  cacheOrNone <- Cache.loadCompletionCacheOptimistically cachePath
  case cacheOrNone of
    Nothing ->
      return []
    Just cache -> do
      let localVarList = LVT.collect loc (Cache.localVarTree cache)
      let localVarList' = nubOrd $ sort $ map Ident.toText localVarList
      return $ map identToCompletionItem localVarList'

getGlobalCompletionItems :: Handle -> Source -> Loc -> App [CompletionItem]
getGlobalCompletionItems h currentSource loc = do
  let currentModule = sourceModule currentSource
  (globalVarList, aliasPresetMap) <- getAllTopCandidate h currentModule
  baseCacheOrNone <-
    Path.getCompletionCachePath (pathHandle h) WholeModule currentSource
      >>= Cache.loadCompletionCacheOptimistically
  let importSummaryOrNone = baseCacheOrNone >>= Cache.rawImportSummary
  let impLoc = getImportLoc importSummaryOrNone
  if loc < impLoc
    then return []
    else do
      directItems <- adjustTopCandidate h importSummaryOrNone currentSource loc aliasPresetMap globalVarList
      let localDefSet = collectLocalDefSet currentSource globalVarList
      importedItems <-
        getImportedSourceCompletionItems h importSummaryOrNone currentSource loc aliasPresetMap localDefSet
      return $ directItems ++ importedItems

getImportLoc :: Maybe RawImportSummary -> Loc
getImportLoc importOrNone =
  case importOrNone of
    Nothing ->
      (1, 1)
    Just (_, loc) ->
      loc

adjustTopCandidate ::
  Handle ->
  Maybe RawImportSummary ->
  Source ->
  Loc ->
  FastPresetSummary ->
  [(Source, [TopCandidate])] ->
  App [CompletionItem]
adjustTopCandidate h summaryOrNone currentSource loc prefixSummary candInfo = do
  currentGlobalLocator <- Locator.constructGlobalLocator currentSource
  let localDefSet = collectLocalDefSet currentSource candInfo
  fmap concat $ forM candInfo $ \(candSource, candList) -> do
    candGlobalLocator <- Locator.constructGlobalLocator candSource
    if not (SP.canImport currentGlobalLocator candGlobalLocator)
      then return []
      else do
        revMap <- liftIO $ Antecedent.getReverseMap (antecedentHandle h)
        locatorOrNone <- getHumanReadableLocator revMap (sourceModule currentSource) candSource
        case locatorOrNone of
          Nothing ->
            return []
          Just locator -> do
            let candIsInCurrentSource = sourceFilePath currentSource == sourceFilePath candSource
            let candIsInCurrentModule = moduleID (sourceModule currentSource) == moduleID (sourceModule candSource)
            let candList' = filter (isAvailableCandidate currentGlobalLocator) candList
            let toCompletionItems =
                  topCandidateToCompletionItem
                    summaryOrNone
                    candIsInCurrentSource
                    candIsInCurrentModule
                    localDefSet
                    prefixSummary
                    locator
                    loc
            if hasImportForLocator summaryOrNone locator
              then return []
              else return $ concatMap toCompletionItems candList'

getImportedSourceCompletionItems ::
  Handle ->
  Maybe RawImportSummary ->
  Source ->
  Loc ->
  FastPresetSummary ->
  S.Set T.Text ->
  App [CompletionItem]
getImportedSourceCompletionItems h summaryOrNone currentSource loc prefixSummary localDefSet = do
  case summaryOrNone of
    Nothing ->
      return []
    Just (entries, _) -> do
      localHandle <- Local.new (globalHandle h) currentSource
      let aliasHandle = Local.aliasHandle localHandle
      currentGlobalLocator <- Locator.constructGlobalLocator currentSource
      resolvedList <- fmap catMaybes $ forM entries $ \entry -> do
        let locatorText = importLocator entry
        sourceOrNone <- resolveImportedSource h aliasHandle currentSource locatorText
        return $ fmap (\candSource -> (candSource, entry)) sourceOrNone
      fmap concat $ forP resolvedList $ \(candSource, entry) -> do
        candListOrNone <- loadTopCandidates h candSource
        case candListOrNone of
          Nothing ->
            return []
          Just candList -> do
            let candIsInCurrentSource = sourceFilePath currentSource == sourceFilePath candSource
            let candIsInCurrentModule = moduleID (sourceModule currentSource) == moduleID (sourceModule candSource)
            let candList' = filter (isAvailableCandidate currentGlobalLocator) candList
            let toCompletionItems =
                  importedTopCandidateToCompletionItem
                    summaryOrNone
                    entry
                    candIsInCurrentSource
                    candIsInCurrentModule
                    localDefSet
                    prefixSummary
                    loc
            return $ concatMap toCompletionItems candList'

hasImportForLocator :: Maybe RawImportSummary -> T.Text -> Bool
hasImportForLocator summaryOrNone locator =
  case summaryOrNone of
    Nothing ->
      False
    Just (summary, _) ->
      any ((locator ==) . importLocator) summary

resolveImportedSource :: Handle -> Alias.Handle -> Source -> T.Text -> App (Maybe Source)
resolveImportedSource h aliasHandle currentSource locatorText = do
  let m = newSourceHint (sourceFilePath currentSource)
  outcome <- liftIO $ runApp $ do
    gl <- liftEither $ GL.reflect m locatorText
    sgl <- Alias.resolveAlias aliasHandle m gl
    candModule <- GetModule.getModule (getModuleHandle h) m (SGL.moduleID sgl) locatorText
    relPath <- addExtension sourceFileExtension $ SL.reify $ SGL.sourceLocator sgl
    STL.shiftToLatest
      (STL.new (antecedentHandle h))
      Source
        { sourceModule = candModule,
          sourceFilePath = getSourceDir candModule </> relPath,
          sourceHint = Just m,
          sourceImportLocator = Just locatorText
        }
  return $ either (const Nothing) Just outcome

loadTopCandidates :: Handle -> Source -> App (Maybe [TopCandidate])
loadTopCandidates h candSource = do
  cachePath <- Path.getCompletionCachePath (pathHandle h) WholeModule candSource
  cacheOrNone <- Cache.loadCompletionCacheOptimistically cachePath
  return $ fmap Cache.topCandidate cacheOrNone

collectLocalDefSet :: Source -> [(Source, [TopCandidate])] -> S.Set T.Text
collectLocalDefSet currentSource candInfo = do
  let extract (candSource, candList) =
        if sourceFilePath candSource == sourceFilePath currentSource
          then map (DD.localLocator . dd) candList
          else []
  S.fromList $ concatMap extract candInfo

isAvailableCandidate :: SGL.StrictGlobalLocator -> TopCandidate -> Bool
isAvailableCandidate currentGlobalLocator topCandidate =
  AV.allows currentGlobalLocator [] (dd topCandidate)

identToCompletionItem :: T.Text -> CompletionItem
identToCompletionItem x = do
  let CompletionItem {..} = toCompletionItem x
  CompletionItem {_kind = Just CompletionItemKind_Variable, ..}

topCandidateToCompletionItem ::
  Maybe RawImportSummary ->
  Bool ->
  Bool ->
  S.Set T.Text ->
  FastPresetSummary ->
  T.Text ->
  Loc ->
  TopCandidate ->
  [CompletionItem]
topCandidateToCompletionItem importSummaryOrNone candIsInCurrentSource candIsInCurrentModule localDefSet presetSummary locator cursorLoc topCandidate = do
  if candIsInCurrentSource && cursorLoc < loc topCandidate
    then []
    else do
      let baseDD = dd topCandidate
      let ll = DD.localLocator baseDD
      let qualifier = Address locator
      let fullyQualified = Qualified qualifier ll
      let bareCollidesWithLocal = not candIsInCurrentSource && S.member ll localDefSet
      let short = if bareCollidesWithLocal then LocallyShadowed qualifier ll else Bare locator ll
      let cands = filter (isProperCand importSummaryOrNone candIsInCurrentModule) [fullyQualified, short]
      flip map cands $ \cand -> do
        let inPresetImport = isInPresetImport presetSummary cand
        let needsTextEdit = not candIsInCurrentSource && not inPresetImport
        let textEditOrNone = if needsTextEdit then interpretCand importSummaryOrNone cand else Nothing
        completionItemFromCandidate locator topCandidate cand textEditOrNone

importedTopCandidateToCompletionItem ::
  Maybe RawImportSummary ->
  RawImportSummaryItem ->
  Bool ->
  Bool ->
  S.Set T.Text ->
  FastPresetSummary ->
  Loc ->
  TopCandidate ->
  [CompletionItem]
importedTopCandidateToCompletionItem summaryOrNone entry candIsInCurrentSource candIsInCurrentModule localDefSet presetSummary cursorLoc topCandidate = do
  if candIsInCurrentSource && cursorLoc < loc topCandidate
    then []
    else do
      let name = DD.localLocator $ dd topCandidate
      let qualifiers = importQualifiers entry
      let qualifier = NE.head qualifiers
      let visibleLocator = qualifierText qualifier
      let qualifiedItems = concatMap (qualifiedCompletionItem candIsInCurrentModule topCandidate name) $ NE.toList qualifiers
      let namespaceItems = importedNamespaceMemberCompletionItems entry candIsInCurrentModule topCandidate name
      let mkBare importAlias =
            if not candIsInCurrentSource && S.member importAlias localDefSet
              then LocallyShadowed qualifier importAlias
              else Bare visibleLocator importAlias
      let bareItems = importedBareCompletionItem summaryOrNone entry name candIsInCurrentModule presetSummary topCandidate mkBare
      qualifiedItems ++ namespaceItems ++ bareItems

qualifiedCompletionItem :: Bool -> TopCandidate -> T.Text -> Qualifier -> [CompletionItem]
qualifiedCompletionItem candIsInCurrentModule topCandidate name qualifier = do
  let fullyQualified = Qualified qualifier name
  if isVisibleCand candIsInCurrentModule fullyQualified
    then [completionItemFromCandidate (qualifierText qualifier) topCandidate fullyQualified Nothing]
    else []

importedNamespaceMemberCompletionItems ::
  RawImportSummaryItem ->
  Bool ->
  TopCandidate ->
  T.Text ->
  [CompletionItem]
importedNamespaceMemberCompletionItems entry candIsInCurrentModule topCandidate name = do
  (importAlias, memberName) <- importedNamespaceMembers entry name
  qualifiedCompletionItem candIsInCurrentModule topCandidate memberName $ ImportAlias importAlias

importedNamespaceMembers :: RawImportSummaryItem -> T.Text -> [(T.Text, T.Text)]
importedNamespaceMembers entry name = do
  SummaryEntry (Just importedName) importAlias <- importEntries entry
  let namespacePrefix = importedName <> nsSep
  case T.stripPrefix namespacePrefix name of
    Just memberName ->
      [(importAlias, memberName)]
    Nothing ->
      []

importedBareCompletionItem ::
  Maybe RawImportSummary ->
  RawImportSummaryItem ->
  T.Text ->
  Bool ->
  FastPresetSummary ->
  TopCandidate ->
  (T.Text -> Cand) ->
  [CompletionItem]
importedBareCompletionItem summaryOrNone entry name candIsInCurrentModule presetSummary topCandidate mkBare = do
  case importAliasesFor entry name of
    [] -> do
      if not (null (namespaceImportAliases entry)) || not (null (importedNamespaceMembers entry name))
        then []
        else do
          let cand = mkBare name
          if not (isVisibleCand candIsInCurrentModule cand)
            then []
            else do
              let inPresetImport = isInPresetImport presetSummary cand
              let textEditOrNone = if inPresetImport then Nothing else interpretCand summaryOrNone cand
              [completionItemFromCandidate (importLocator entry) topCandidate cand textEditOrNone]
    candidateAliases ->
      flip concatMap candidateAliases $ \importAlias -> do
        let cand = mkBare importAlias
        if isVisibleCand candIsInCurrentModule cand
          then [completionItemFromCandidate (visibleImportLocator entry) topCandidate cand Nothing]
          else []

namespaceImportAliases :: RawImportSummaryItem -> [T.Text]
namespaceImportAliases entry =
  [importAlias | SummaryEntry Nothing importAlias <- importEntries entry]

importBareNames :: RawImportSummaryItem -> [T.Text]
importBareNames entry =
  [name | SummaryEntry (Just name) importAlias <- importEntries entry, name == importAlias]

importAliases :: RawImportSummaryItem -> [T.Text]
importAliases entry =
  [importAlias | SummaryEntry _ importAlias <- importEntries entry]

importAliasesFor :: RawImportSummaryItem -> T.Text -> [T.Text]
importAliasesFor entry name =
  [importAlias | SummaryEntry (Just name') importAlias <- importEntries entry, name' == name]

importQualifiers :: RawImportSummaryItem -> NE.NonEmpty Qualifier
importQualifiers entry =
  case namespaceImportAliases entry of
    [] ->
      Address (importLocator entry) NE.:| []
    importAlias : rest ->
      ImportAlias importAlias NE.:| map ImportAlias rest

visibleImportLocator :: RawImportSummaryItem -> T.Text
visibleImportLocator entry =
  qualifierText $ NE.head $ importQualifiers entry

completionItemFromCandidate :: T.Text -> TopCandidate -> Cand -> Maybe [TextEdit] -> CompletionItem
completionItemFromCandidate locator topCandidate cand textEditOrNone = do
  let CompletionItem {..} = toCompletionItem $ reifyCand cand
  let _kind = Just $ fromCandidateKind $ kind topCandidate
  let _labelDetails = Just CompletionItemLabelDetails {_description = Just ("in " <> locator), _detail = Nothing}
  CompletionItem
    { _kind,
      _labelDetails,
      _insertText = candInsertText cand,
      _additionalTextEdits = textEditOrNone,
      ..
    }

data Qualifier
  = Address T.Text
  | ImportAlias T.Text

data Cand
  = Qualified Qualifier T.Text
  | Bare T.Text T.Text
  | LocallyShadowed Qualifier T.Text

isProperCand :: Maybe RawImportSummary -> Bool -> Cand -> Bool
isProperCand summaryOrNone candIsInCurrentModule cand =
  not (isAmbiguousCand summaryOrNone cand) && isVisibleCand candIsInCurrentModule cand

isAmbiguousCand :: Maybe RawImportSummary -> Cand -> Bool
isAmbiguousCand summaryOrNone cand = do
  case cand of
    Bare gl ll ->
      case summaryOrNone of
        Nothing ->
          False
        Just (summary, _) ->
          shouldRemoveLocatorPair (gl, ll) summary
    _ ->
      False

isVisibleCand :: Bool -> Cand -> Bool
isVisibleCand candIsInCurrentModule cand =
  if candIsInCurrentModule
    then True
    else do
      case cand of
        Bare gl ll ->
          isVisibleGlobalLocator gl && isVisibleLocalLocator ll
        Qualified qualifier ll ->
          isVisibleQualifier qualifier && isVisibleLocalLocator ll
        LocallyShadowed qualifier ll ->
          isVisibleQualifier qualifier && isVisibleLocalLocator ll

isVisibleQualifier :: Qualifier -> Bool
isVisibleQualifier qualifier =
  case qualifier of
    Address locator ->
      isVisibleGlobalLocator locator
    ImportAlias _ ->
      True

isVisibleGlobalLocator :: T.Text -> Bool
isVisibleGlobalLocator gl =
  not ("._" `T.isInfixOf` gl)

isVisibleLocalLocator :: T.Text -> Bool
isVisibleLocalLocator ll =
  not ("_" `T.isPrefixOf` ll)

shouldRemoveLocatorPair :: (T.Text, T.Text) -> [RawImportSummaryItem] -> Bool
shouldRemoveLocatorPair (gl, ll) =
  any (\entry -> gl /= visibleImportLocator entry && ll `elem` importAliases entry)

isInPresetImport :: FastPresetSummary -> Cand -> Bool
isInPresetImport presetSummary cand =
  case cand of
    Qualified qualifier _ ->
      S.member (qualifierText qualifier) (aliasSet presetSummary)
    LocallyShadowed qualifier _ ->
      S.member (qualifierText qualifier) (aliasSet presetSummary)
    Bare locator ll ->
      case Map.lookup locator (presetMap presetSummary) of
        Nothing ->
          False
        Just lls ->
          ll `elem` lls

interpretCand :: Maybe RawImportSummary -> Cand -> Maybe [TextEdit]
interpretCand importSummaryOrNone cand =
  case importSummaryOrNone of
    Nothing -> do
      Just $ interpretCand' cand
    Just (summary, _) -> do
      if isAlreadyImported summary cand
        then Nothing
        else Just $ interpretCand' cand

interpretCand' :: Cand -> [TextEdit]
interpretCand' cand = do
  let edit = inImportBlock $ constructEditText cand <> "\n"
  let pos = Position {_line = 0, _character = 0}
  [TextEdit {_range = Range {_start = pos, _end = pos}, _newText = edit}]

reifyCand :: Cand -> T.Text
reifyCand cand =
  case cand of
    Qualified qualifier ll ->
      qualify qualifier ll
    Bare _ ll ->
      ll
    LocallyShadowed _ ll ->
      ll

candInsertText :: Cand -> Maybe T.Text
candInsertText cand =
  case cand of
    LocallyShadowed qualifier ll ->
      Just $ qualify qualifier ll
    _ ->
      Nothing

isAlreadyImported :: [RawImportSummaryItem] -> Cand -> Bool
isAlreadyImported summary cand =
  case cand of
    Qualified qualifier _ ->
      qualifierText qualifier `elem` map visibleImportLocator summary
    LocallyShadowed qualifier _ ->
      qualifierText qualifier `elem` map visibleImportLocator summary
    Bare _ ll ->
      ll `elem` concatMap importBareNames summary

constructEditText :: Cand -> T.Text
constructEditText cand =
  case cand of
    Qualified qualifier _ ->
      "  " <> qualifierText qualifier <> ","
    LocallyShadowed qualifier _ ->
      "  " <> qualifierText qualifier <> ","
    Bare gl ll -> do
      "  " <> gl <> " {" <> ll <> "}" <> ","

qualifierText :: Qualifier -> T.Text
qualifierText qualifier =
  case qualifier of
    Address locator ->
      locator
    ImportAlias name ->
      name

qualify :: Qualifier -> T.Text -> T.Text
qualify qualifier name =
  case qualifier of
    Address locator ->
      locator <> doubleColon <> name
    ImportAlias importAlias ->
      importAlias <> nsSep <> name

inImportBlock :: T.Text -> T.Text
inImportBlock text =
  "import {\n" <> text <> "}\n\n"

toCompletionItem :: T.Text -> CompletionItem
toCompletionItem x =
  CompletionItem
    { _label = x,
      _labelDetails = Nothing,
      _kind = Nothing,
      _tags = Nothing,
      _detail = Nothing,
      _documentation = Nothing,
      _deprecated = Nothing,
      _preselect = Nothing,
      _sortText = Nothing,
      _filterText = Nothing,
      _insertText = Nothing,
      _insertTextFormat = Nothing,
      _insertTextMode = Nothing,
      _textEdit = Nothing,
      _textEditText = Nothing,
      _additionalTextEdits = Nothing,
      _commitCharacters = Nothing,
      _command = Nothing,
      _data_ = Nothing
    }

positionToLoc :: Position -> Loc
positionToLoc Position {_line, _character} =
  (fromIntegral $ _line + 1, fromIntegral $ _character + 1)

getAllTopCandidate :: Handle -> Module -> App ([(Source, [TopCandidate])], FastPresetSummary)
getAllTopCandidate h currentModule = do
  dependencies <- GetDependency.getAllDependencies (getDependencyHandle h) currentModule
  currentCandList <- getModuleTopCandidates h currentModule
  (candListList, aliasPresetInfo) <- unzip <$> forP dependencies (getAllTopCandidate' h)
  let aliasList = getAliasListWithEnabledPresets currentModule
  let aliasPresetMap = constructAliasPresetMap aliasPresetInfo
  let presetSummary =
        concat $ flip map aliasList $ \alias -> do
          let alias' = MA.reify alias
          case Map.lookup alias' aliasPresetMap of
            Nothing ->
              []
            Just presetMap ->
              reifyPresetMap (MA.reify alias) presetMap
  return (currentCandList ++ concat candListList, fromPresetSummary presetSummary)

data FastPresetSummary = FastPresetSummary
  { presetMap :: Map.HashMap T.Text (S.Set T.Text),
    aliasSet :: S.Set T.Text
  }

fromPresetSummary :: PresetSummary -> FastPresetSummary
fromPresetSummary summary =
  FastPresetSummary
    { presetMap = Map.fromList $ map (second $ S.fromList . map BN.reify) summary,
      aliasSet = S.fromList $ map fst summary
    }

constructAliasPresetMap :: [(T.Text, Module)] -> AliasPresetMap
constructAliasPresetMap =
  Map.fromList . map (second modulePresetMap)

getAllTopCandidate' :: Handle -> (MA.ModuleAlias, Module) -> App ([(Source, [TopCandidate])], (T.Text, Module))
getAllTopCandidate' h (alias, candModule) = do
  candidates <- getModuleTopCandidates h candModule
  return (candidates, (MA.reify alias, candModule))

getModuleTopCandidates :: Handle -> Module -> App [(Source, [TopCandidate])]
getModuleTopCandidates h candModule = do
  cacheSeq <- GAC.getAllCompletionCachesInModule (gacHandle h) candModule
  return $ map (second Cache.topCandidate) cacheSeq

fromCandidateKind :: CandidateKind -> CompletionItemKind
fromCandidateKind candidateKind =
  case candidateKind of
    Constant ->
      CompletionItemKind_Constant
    Constructor ->
      CompletionItemKind_Constructor
    Function ->
      CompletionItemKind_Function

getHumanReadableLocator :: Antecedent.RevMap -> Module -> Source -> App (Maybe T.Text)
getHumanReadableLocator revMap currentModule source = do
  let sourceModuleID = moduleID $ sourceModule source
  baseReadableLocator <- getBaseReadableLocator source
  return $ _getHumanReadableLocator revMap currentModule sourceModuleID baseReadableLocator

_getHumanReadableLocator :: Antecedent.RevMap -> Module -> MID.ModuleID -> T.Text -> Maybe T.Text
_getHumanReadableLocator revMap currentModule sourceModuleID baseReadableLocator = do
  case sourceModuleID of
    MID.Main -> do
      Just $ MA.reify MA.thisModuleAlias <> doubleColon <> baseReadableLocator
    MID.Base -> do
      Just $ "base" <> doubleColon <> baseReadableLocator
    MID.Library digest -> do
      let digestMap = getDigestMap currentModule
      case Map.lookup digest digestMap of
        Nothing -> do
          case Map.lookup sourceModuleID revMap of
            Just midSet ->
              _getHumanReadableLocator' revMap currentModule (S.toList midSet) baseReadableLocator
            Nothing ->
              Nothing
        Just aliasList -> do
          let alias = BN.reify $ MA.extract $ NE.head aliasList
          Just $ alias <> doubleColon <> baseReadableLocator

_getHumanReadableLocator' :: Antecedent.RevMap -> Module -> [MID.ModuleID] -> T.Text -> Maybe T.Text
_getHumanReadableLocator' revMap currentModule midList baseReadableLocator = do
  case midList of
    [] ->
      Nothing
    mid : rest -> do
      case _getHumanReadableLocator revMap currentModule mid baseReadableLocator of
        Just locator ->
          Just locator
        Nothing ->
          _getHumanReadableLocator' revMap currentModule rest baseReadableLocator

filterCompletionItems :: Maybe VirtualFile -> Position -> [CompletionItem] -> [CompletionItem]
filterCompletionItems fileOrNone pos items =
  case fileOrNone of
    Nothing ->
      items
    Just vfile -> do
      case extractSymbolAtPosition vfile pos of
        Nothing ->
          items
        Just prefix ->
          filter (\item -> prefix `T.isPrefixOf` (item ^. J.label)) items

extractSymbolAtPosition :: VirtualFile -> Position -> Maybe T.Text
extractSymbolAtPosition vfile pos = do
  let content = virtualFileText vfile
  let lines' = T.lines content
  let lineNum = fromIntegral $ pos ^. J.line
  let charNum = fromIntegral $ pos ^. J.character
  line <- lines' !? lineNum
  Just $ extractIdentifierAt line charNum

extractIdentifierAt :: T.Text -> Int -> T.Text
extractIdentifierAt line pos = do
  let (before, _) = T.splitAt pos line
  T.reverse $ T.takeWhile (not . isBoundaryChar) $ T.reverse before

isBoundaryChar :: Char -> Bool
isBoundaryChar c =
  S.member c nonSymbolCharSet
