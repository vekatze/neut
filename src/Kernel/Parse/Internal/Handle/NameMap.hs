module Kernel.Parse.Internal.Handle.NameMap
  ( Handle,
    new,
    insert,
    registerGeist,
    reportMissingDefinitions,
    activateTopLevelNames,
    withCurrentTopLevelName,
    recordRuleParts,
    lookup,
    lookupHeadOnlyKind,
    getGlobalNames,
    getGlobalNames',
  )
where

import App.App (App)
import App.Error
import App.Run (raiseCritical, raiseError)
import Control.Monad
import Control.Monad.Except (MonadError (throwError))
import Control.Monad.IO.Class (MonadIO (liftIO))
import Data.HashMap.Strict qualified as Map
import Data.IORef
import Data.Text qualified as T
import Kernel.Common.CreateGlobalHandle qualified as Global
import Kernel.Common.GlobalName (getIsConstLike)
import Kernel.Common.GlobalName qualified as GN
import Kernel.Common.Handle.Global.Env qualified as Env
import Kernel.Common.Handle.Global.ModulePath (renderDD)
import Kernel.Common.Handle.Global.ModulePath qualified as ModulePath
import Kernel.Common.Handle.Global.Platform qualified as Platform
import Kernel.Common.Handle.Local.Tag qualified as Tag
import Kernel.Common.TopNameMap
import Kernel.Parse.Internal.Handle.Unused qualified as Unused
import Kernel.Parse.Internal.Handle.UnusedTopLevelName qualified as UnusedTopLevelName
import Language.Common.Arity qualified as Arity
import Language.Common.BaseName qualified as BN
import Language.Common.DataInfo qualified as DI
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.HeadOnlyKind qualified as HOK
import Language.Common.Ident.Reify qualified as Ident
import Language.Common.IsActual (IsActual)
import Language.Common.IsConstLike
import Language.Common.IsDestPassing
import Language.Common.NominalTag
import Language.Common.PrimOp.FromText qualified as PrimOp
import Language.Common.PrimType.FromText qualified as PT
import Language.Common.StmtKind qualified as SK
import Language.Common.StrictGlobalLocator qualified as SGL
import Language.RawTerm.RawStmt
import Language.RawTerm.RawTerm qualified as RT
import Language.Term.Stmt
import Logger.Hint
import Logger.Hint qualified as Hint
import Logger.Log (Log, newLog)
import Logger.LogLevel (LogLevel (Error))
import SyntaxTree.Series qualified as SE
import Prelude hiding (lookup)

data Handle = Handle
  { envHandle :: Env.Handle,
    modulePathMap :: ModulePath.ModulePathMap,
    platformHandle :: Platform.Handle,
    tagHandle :: Tag.Handle,
    unusedHandle :: Unused.Handle,
    topLevelReferenceLog :: UnusedTopLevelName.ReferenceLog,
    nameMapRef :: IORef TopNameMap,
    geistMapRef :: IORef (Map.HashMap DD.DefiniteDescription (Hint, IsConstLike)),
    currentTopLevelName :: Maybe DD.DefiniteDescription
  }

type NameEntry =
  (DD.DefiniteDescription, TopNameInfo)

new :: Global.Handle -> Unused.Handle -> UnusedTopLevelName.ReferenceLog -> Tag.Handle -> IO Handle
new (Global.Handle {..}) unusedHandle topLevelReferenceLog tagHandle = do
  modulePathMap <- ModulePath.get modulePathHandle
  nameMapRef <- newIORef Map.empty
  geistMapRef <- newIORef Map.empty
  let currentTopLevelName = Nothing
  return $ Handle {..}

withCurrentTopLevelName :: Maybe DD.DefiniteDescription -> Handle -> Handle
withCurrentTopLevelName currentTopLevelName h =
  h {currentTopLevelName}

recordRuleParts :: Handle -> DD.DefiniteDescription -> IO ()
recordRuleParts h name =
  forM_ [DD.getLeafDD name, DD.getNodeDD name, DD.getRootDD name] $
    UnusedTopLevelName.recordReference (topLevelReferenceLog h) (Just name)

insert :: Handle -> [NameEntry] -> App ()
insert h nameArrowList = do
  forM_ nameArrowList $ \(dd, (m, mTag, gn)) -> do
    ensureDefFreshness h m dd mTag (getIsConstLike gn)
    liftIO $ insertToNameMap h dd m mTag gn

registerGeist :: Handle -> NominalTag -> RT.RawGeist DD.DefiniteDescription -> App ()
registerGeist h tag RT.RawGeist {..} = do
  let expParams' = RT.extractParams expParams
  let impParams' = RT.extractParams impParams
  let defaultParams' = map fst $ SE.extract $ fst defaultParams
  let arity = Arity.fromInt $ length impParams' + length defaultParams' + length expParams'
  let name' = fst name
  ensureGeistFreshness h loc name'
  ensureDefFreshness h loc name' (Just tag) isConstLike
  liftIO $ insertToGeistMap h name' loc isConstLike
  liftIO $ insertToNameMap h name' loc (Just tag) $ do
    if isTermTag tag
      then nominalTagToGlobalName tag arity isConstLike (isDestPassingTag tag)
      else GN.TopLevelFuncType arity isConstLike False

lookup ::
  Handle ->
  Hint.Hint ->
  SGL.StrictGlobalLocator ->
  [BN.BaseName] ->
  DD.DefiniteDescription ->
  App (LookupResult (Hint, GN.GlobalName))
lookup h m currentLocator bodyContext name = do
  nameMap <- liftIO $ readIORef (nameMapRef h)
  case lookupAvailable currentLocator bodyContext name nameMap of
    Found (mFound, _tag, gn) -> do
      liftIO $ Unused.deleteGlobalLocator (unusedHandle h) $ DD.globalLocator name
      liftIO $ UnusedTopLevelName.recordReference (topLevelReferenceLog h) (currentTopLevelName h) name
      return $ Found (mFound, gn)
    Hidden ->
      return Hidden
    Missing
      | Just primType <- PT.fromDefiniteDescription name ->
          return $ Found (m, GN.PrimType primType)
      | Just primOp <- PrimOp.fromDefiniteDescription name ->
          return $ Found (m, GN.PrimOp primOp)
      | otherwise -> do
          return Missing

ensureDefFreshness :: Handle -> Hint.Hint -> DD.DefiniteDescription -> Maybe NominalTag -> Bool -> App ()
ensureDefFreshness h m name mTag isConstLike = do
  gmap <- liftIO $ readIORef (geistMapRef h)
  topNameMap <- liftIO $ readIORef (nameMapRef h)
  case (Map.lookup name gmap, Map.lookup name topNameMap) of
    (Just _, Nothing) -> do
      let name' = renderDD (modulePathMap h) name
      raiseCritical m $ "`" <> name' <> "` is defined nominally but not registered in the top name map"
    (Just (mGeist, isConstLike'), Just (_, mNominalTag, _)) -> do
      let name' = renderDD (modulePathMap h) name
      nominalTag <-
        case mNominalTag of
          Just tag ->
            return tag
          Nothing ->
            raiseError m $ "`" <> name' <> "` cannot be declared nominally"
      actualTag <-
        case mTag of
          Just tag ->
            return tag
          Nothing ->
            raiseError m $ "`" <> name' <> "` cannot be defined to satisfy a nominal declaration"
      unless (sameNominalKind nominalTag actualTag) $ do
        raiseError m $
          "`"
            <> name'
            <> "` is declared as `"
            <> nominalTagToText nominalTag
            <> "`, but defined as `"
            <> nominalTagToText actualTag
            <> "`"
      case (isConstLike', isConstLike) of
        (True, False) -> do
          raiseError m $ "`" <> name' <> "` is declared as a constant, but defined as a non-constant"
        (False, True) -> do
          raiseError m $ "`" <> name' <> "` is declared as a non-constant, but defined as a constant"
        _ -> do
          liftIO $ removeFromGeistMap h name
          liftIO $ removeFromDefNameMap h name
          liftIO $ Tag.insertGlobalVar (tagHandle h) mGeist name isConstLike m
    (Nothing, Just _) -> do
      let name' = renderDD (modulePathMap h) name
      raiseError m $ "`" <> name' <> "` is already defined"
    (Nothing, Nothing) ->
      return ()

ensureGeistFreshness :: Handle -> Hint.Hint -> DD.DefiniteDescription -> App ()
ensureGeistFreshness h m name = do
  geistMap <- liftIO $ readIORef (geistMapRef h)
  when (Map.member name geistMap) $ do
    let name' = renderDD (modulePathMap h) name
    raiseError m $ "`" <> name' <> "` is already defined"

reportMissingDefinitions :: Handle -> App ()
reportMissingDefinitions h = do
  geistMap <- liftIO $ readIORef (geistMapRef h)
  let geistNameToHint = Map.toList geistMap
  let errorList = map (uncurry geistToRemark) geistNameToHint
  if null errorList
    then return ()
    else throwError $ MakeError errorList

lookupHeadOnlyKind :: Handle -> DD.DefiniteDescription -> IO (Maybe HOK.HeadOnlyKind)
lookupHeadOnlyKind h dd = do
  nameMap <- readIORef (nameMapRef h)
  return $ Map.lookup dd nameMap >>= \(_, tagOrNone, _) -> tagOrNone >>= getHeadOnlyKind

insertToNameMap :: Handle -> DD.DefiniteDescription -> Hint -> Maybe NominalTag -> GN.GlobalName -> IO ()
insertToNameMap h dd m mTag gn = do
  modifyIORef' (nameMapRef h) $ Map.insert dd (m, mTag, gn)

insertToGeistMap :: Handle -> DD.DefiniteDescription -> Hint -> IsConstLike -> IO ()
insertToGeistMap h dd m isConstLike = do
  modifyIORef' (geistMapRef h) $ Map.insert dd (m, isConstLike)

removeFromGeistMap :: Handle -> DD.DefiniteDescription -> IO ()
removeFromGeistMap h dd = do
  modifyIORef' (geistMapRef h) $ Map.delete dd

removeFromDefNameMap :: Handle -> DD.DefiniteDescription -> IO ()
removeFromDefNameMap h dd = do
  modifyIORef' (nameMapRef h) $ Map.delete dd

activateTopLevelNames :: Handle -> TopNameMap -> IO ()
activateTopLevelNames h namesInSource = do
  forM_ (Map.toList namesInSource) $ \(dd, (mDef, mTag, gn)) ->
    insertToNameMap h dd mDef mTag gn

getGlobalNames :: [PostRawStmt] -> [NameEntry]
getGlobalNames stmtList = do
  concatMap _getGlobalNames stmtList

_getGlobalNames :: PostRawStmt -> [NameEntry]
_getGlobalNames stmt = do
  case stmt of
    PostRawStmtDefineTerm _ stmtKind (RT.RawDef {geist}) ->
      getGlobalNamesFromDefTerm stmtKind geist
    PostRawStmtDefineType _ stmtKind (RT.RawTypeDef {typeGeist}) ->
      getGlobalNamesFromDefType stmtKind typeGeist
    PostRawStmtVariadic kind m name -> do
      [(name, (m, Nothing, GN.Rule kind))]
    PostRawStmtNominal {} -> do
      []
    PostRawStmtDefineResource _ m isActual (name, _) _ _ _ _ -> do
      [(name, (m, Just (resourceTag isActual), GN.TopLevelFuncType Arity.zero True False))]
    PostRawStmtTrope _ m (name, _) _ _ -> do
      [(name, (m, Nothing, GN.Trope))]
    PostRawStmtForeign {} ->
      []
    PostRawStmtExpose {} ->
      []
    PostRawStmtNamespace m name children ->
      (name, (m, Nothing, GN.Namespace)) : concatMap _getGlobalNames children

getGlobalNamesFromDefTerm ::
  RawStmtKindTerm DD.DefiniteDescription ->
  RT.RawGeist DD.DefiniteDescription ->
  [NameEntry]
getGlobalNamesFromDefTerm stmtKind geist = do
  let name = fst $ RT.name geist
  let impParams = RT.extractParams $ RT.impParams geist
  let defaultParams = map fst $ SE.extract $ fst $ RT.defaultParams geist
  let expParams = RT.extractParams $ RT.expParams geist
  let isConstLike = RT.isConstLike geist
  let m = RT.loc geist
  let arity = Arity.fromInt $ length impParams + length defaultParams + length expParams
  case stmtKindTermToNominalTag stmtKind of
    Just tag -> do
      let gn = stmtKindTermToGlobalName stmtKind arity isConstLike (isDestPassingTag tag)
      [(name, (m, Just tag, gn))]
    Nothing ->
      []

getGlobalNamesFromDefType ::
  RawStmtKindType ->
  RT.RawGeist DD.DefiniteDescription ->
  [NameEntry]
getGlobalNamesFromDefType stmtKind geist = do
  let name = fst $ RT.name geist
  let impParams = RT.extractParams $ RT.impParams geist
  let defaultParams = map fst $ SE.extract $ fst $ RT.defaultParams geist
  let expParams = RT.extractParams $ RT.expParams geist
  let isConstLike = RT.isConstLike geist
  let m = RT.loc geist
  let arity = Arity.fromInt $ length impParams + length defaultParams + length expParams
  let mTag = stmtKindTypeToNominalTag stmtKind
  case stmtKind of
    SK.Alias ->
      [(name, (m, mTag, GN.TopLevelFuncType arity isConstLike False))]
    SK.Data dataName dataParams consInfoList _ -> do
      let dataArity = Arity.fromInt $ length dataParams
      let consNameArrowList = map (toConsNameArrow (\(_, _, x, _, _, _) -> x) dataArity) consInfoList
      (dataName, (m, mTag, GN.Data dataArity (map stripTag consNameArrowList) isConstLike)) : consNameArrowList

getGlobalNames' :: [Stmt] -> [NameEntry]
getGlobalNames' stmtList = do
  concatMap _getGlobalNames' stmtList

_getGlobalNames' :: Stmt -> [NameEntry]
_getGlobalNames' stmt = do
  case stmt of
    StmtDefine isConstLike stmtKind (SavedHint m) name impParams expParams defaultParams _ _ -> do
      let defaultParamBinders = map fst defaultParams
      let arity = Arity.fromInt $ length $ impParams ++ defaultParamBinders ++ expParams
      case stmtKindTermToNominalTag stmtKind of
        Just tag -> do
          let gn = stmtKindTermToGlobalName stmtKind arity isConstLike (isDestPassingTag tag)
          [(name, (m, Just tag, gn))]
        Nothing ->
          []
    StmtDefineType isConstLike stmtKind (SavedHint m) name impParams expParams defaultParams _ _ -> do
      let defaultParamBinders = map fst defaultParams
      let arity = Arity.fromInt $ length $ impParams ++ defaultParamBinders ++ expParams
      let mTag = stmtKindTypeToNominalTag stmtKind
      case stmtKind of
        SK.Alias ->
          [(name, (m, mTag, GN.TopLevelFuncType arity isConstLike False))]
        SK.Data dataName dataParams consInfoList _ -> do
          let dataArity = Arity.fromInt $ length dataParams
          let consNameArrowList = map (toConsNameArrow (\(_, _, x, _) -> Ident.toText x) dataArity) consInfoList
          let dataGlobalName = GN.Data dataArity (map stripTag consNameArrowList) isConstLike
          (dataName, (m, mTag, dataGlobalName)) : consNameArrowList
    StmtDefineResource (SavedHint m) _ name _ _ _ _ _ -> do
      [(name, (m, Nothing, GN.TopLevelFuncType Arity.arityS4 True False))]
    StmtTrope (SavedHint m) name _ -> do
      [(name, (m, Nothing, GN.Trope))]
    StmtVariadic kind (SavedHint m) name -> do
      [(name, (m, Nothing, GN.Rule kind))]
    StmtForeign {} ->
      []
    StmtExpose {} ->
      []
    StmtNamespace (SavedHint m) name ->
      [(name, (m, Nothing, GN.Namespace))]

toConsNameArrow ::
  (a -> T.Text) ->
  Arity.Arity ->
  DI.StmtConsInfo a ->
  NameEntry
toConsNameArrow nameOf dataArity (SavedHint m, consInfo) = do
  let consImpParamNames = map nameOf $ DI.consImpParams consInfo
  let consArity = Arity.fromInt $ length $ DI.consParams consInfo
  let consDD = DI.consName consInfo
  let discriminant = DI.discriminant consInfo
  let isConstLikeCons = DI.isConstLike consInfo
  let sourceFlags = map DI.isFieldMixed $ DI.consParamHints consInfo
  let consGlobalName = GN.DataIntro dataArity consImpParamNames consArity discriminant isConstLikeCons sourceFlags
  (consDD, (m, Nothing, consGlobalName))

geistToRemark :: DD.DefiniteDescription -> (Hint, a) -> Log
geistToRemark dd (m, _) =
  newLog m Error $ "This nominal definition of `" <> DD.localLocator dd <> "` lacks a real definition"

stripTag :: NameEntry -> (DD.DefiniteDescription, (Hint, GN.GlobalName))
stripTag (dd, (m, _tag, gn)) =
  (dd, (m, gn))

stmtKindTermToNominalTag :: SK.BaseStmtKindTerm name binder t -> Maybe NominalTag
stmtKindTermToNominalTag stmtKind =
  case stmtKind of
    SK.Define ->
      Just Define
    SK.DestPassing ->
      Just DestPassing
    SK.DestPassingInline ->
      Just DestPassingInline
    SK.Inline ->
      Just Inline
    SK.Constant ->
      Just Constant
    SK.ConstantMeta ->
      Just ConstantMeta
    SK.Macro ->
      Just Macro
    SK.MacroInline ->
      Just MacroInline
    SK.Main _ ->
      Just Define
    SK.DataIntro {} ->
      Nothing

stmtKindTermToGlobalName ::
  SK.BaseStmtKindTerm name binder t ->
  Arity.Arity ->
  IsConstLike ->
  IsDestPassing ->
  GN.GlobalName
stmtKindTermToGlobalName stmtKind arity isConstLike isDestPassing =
  case stmtKind of
    SK.ConstantMeta ->
      GN.TopLevelMetaTerm arity isConstLike
    SK.Macro ->
      GN.TopLevelMetaTerm arity isConstLike
    SK.MacroInline ->
      GN.TopLevelMetaTerm arity isConstLike
    _ ->
      GN.TopLevelFuncTerm arity isConstLike isDestPassing

nominalTagToGlobalName ::
  NominalTag ->
  Arity.Arity ->
  IsConstLike ->
  IsDestPassing ->
  GN.GlobalName
nominalTagToGlobalName tag arity isConstLike isDestPassing =
  case tag of
    ConstantMeta ->
      GN.TopLevelMetaTerm arity isConstLike
    Macro ->
      GN.TopLevelMetaTerm arity isConstLike
    MacroInline ->
      GN.TopLevelMetaTerm arity isConstLike
    _ ->
      GN.TopLevelFuncTerm arity isConstLike isDestPassing

resourceTag :: IsActual -> NominalTag
resourceTag isActual =
  if isActual
    then ResourceActual
    else Resource

stmtKindTypeToNominalTag :: SK.BaseStmtKindType binder -> Maybe NominalTag
stmtKindTypeToNominalTag stmtKind =
  case stmtKind of
    SK.Alias ->
      Nothing
    SK.Data {} ->
      Just Data
