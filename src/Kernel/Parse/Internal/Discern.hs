module Kernel.Parse.Internal.Discern (discernStmtList) where

import App.App (App)
import App.Error qualified as E
import App.Run (raiseCritical, raiseError)
import Control.Comonad.Cofree hiding (section)
import Control.Monad
import Control.Monad.Except (MonadError (catchError, throwError), liftEither)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Data.Containers.ListUtils qualified as ListUtils
import Data.Functor ((<&>))
import Data.HashMap.Strict qualified as Map
import Data.List ((\\))
import Data.List qualified as List
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Vector qualified as V
import Gensym.Gensym qualified as Gensym
import Kernel.Common.Arch qualified as Arch
import Kernel.Common.Const
import Kernel.Common.GlobalName qualified as GN
import Kernel.Common.Handle.Global.ModulePath (renderDD)
import Kernel.Common.Handle.Global.ParamKey (DefaultKey, ExpKey, showKeyList)
import Kernel.Common.Handle.Global.ParamKey qualified as ParamKey
import Kernel.Common.Handle.Global.Platform qualified as Platform
import Kernel.Common.Handle.Local.Locator qualified as Locator
import Kernel.Common.Handle.Local.SymLoc qualified as SymLoc
import Kernel.Common.Handle.Local.Tag qualified as Tag
import Kernel.Common.Handle.Local.TopCandidate qualified as TopCandidate
import Kernel.Common.OS qualified as OS
import Kernel.Common.Platform qualified as P
import Kernel.Common.TopCandidate
import Kernel.Parse.Internal.Discern.Handle qualified as H
import Kernel.Parse.Internal.Discern.Name
import Kernel.Parse.Internal.Discern.Noema
import Kernel.Parse.Internal.Discern.PatternMatrix
import Kernel.Parse.Internal.Discern.Struct
import Kernel.Parse.Internal.Handle.Alias qualified as Alias
import Kernel.Parse.Internal.Handle.NameMap qualified as NameMap
import Kernel.Parse.Internal.Handle.PreDecl qualified as PreDecl
import Kernel.Parse.Internal.Handle.Unused qualified as Unused
import Kernel.Parse.Layer
import Kernel.Parse.NameEnv
import Kernel.Parse.Pattern qualified as PAT
import Kernel.Parse.Stage
import Kernel.Parse.VarDefKind qualified as VDK
import Language.Common.Annotation qualified as AN
import Language.Common.Arity qualified as Arity
import Language.Common.Attr.Lam qualified as AttrL
import Language.Common.BaseName qualified as BN
import Language.Common.Binder
import Language.Common.CallConvSpec qualified as CCS
import Language.Common.CallSite (IsDestinationCall, IsSourceArg)
import Language.Common.CodeVariant qualified as CV
import Language.Common.Const (isAnonymousName)
import Language.Common.CreateSymbol qualified as Gensym
import Language.Common.DataInfo qualified as DI
import Language.Common.DefaultArgs qualified as DefaultArgs
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.ExternalName qualified as EN
import Language.Common.Foreign qualified as F
import Language.Common.ForeignCodType qualified as FCT
import Language.Common.Geist qualified as G
import Language.Common.HeadOnlyKind qualified as HOK
import Language.Common.Ident
import Language.Common.Ident.Reify qualified as Ident
import Language.Common.ImpArgs qualified as ImpArgs
import Language.Common.IsConstLike (IsConstLike)
import Language.Common.LamKind qualified as LK
import Language.Common.Literal qualified as LI
import Language.Common.LocalDefKind qualified as LDK
import Language.Common.LowMagic qualified as LM
import Language.Common.Magic qualified as M
import Language.Common.ModuleAlias (coreModuleAlias)
import Language.Common.Noema qualified as N
import Language.Common.NominalTag (isTemplateTag)
import Language.Common.NumericLiteral
import Language.Common.PiKind qualified as PK
import Language.Common.PrimType qualified as PT
import Language.Common.RuleKind (RuleKind (RuleLeft, RuleRight))
import Language.Common.SlotSize
import Language.Common.StmtKind qualified as SK
import Language.Common.Text.Util
import Language.Common.VarKind qualified as VK
import Language.RawTerm.CreateHole qualified as RT
import Language.RawTerm.Key
import Language.RawTerm.LetKind (LetKind)
import Language.RawTerm.LetKind qualified as LetKind
import Language.RawTerm.Locator qualified as L
import Language.RawTerm.Name
import Language.RawTerm.NecessityVariant
import Language.RawTerm.RawBinder
import Language.RawTerm.RawIdent
import Language.RawTerm.RawPattern qualified as RP
import Language.RawTerm.RawStmt
import Language.RawTerm.RawTerm qualified as RT
import Language.WeakTerm.CreateHole qualified as WT
import Language.WeakTerm.FreeVars (freeVars)
import Language.WeakTerm.WeakPrimValue qualified as WPV
import Language.WeakTerm.WeakStmt
import Language.WeakTerm.WeakTerm qualified as WT
import Logger.Hint
import Logger.Log qualified as L
import Logger.LogLevel qualified as L
import SyntaxTree.C
import SyntaxTree.Series qualified as SE

discernStmtList :: H.Handle -> [PostRawStmt] -> App [WeakStmt]
discernStmtList h =
  fmap concat . mapM (discernStmt h)

raiseInvalidNumericLiteral :: Hint -> NumericClass -> T.Text -> App a
raiseInvalidNumericLiteral m numericClass text =
  raiseError m $
    "Invalid "
      <> numericClassToText numericClass
      <> " literal: `"
      <> text
      <> "`"

discernStmt :: H.Handle -> PostRawStmt -> App [WeakStmt]
discernStmt h stmt = do
  case stmt of
    PostRawStmtDefineTerm _ stmtKind (RT.RawDef {geist, body, endLoc}) -> do
      registerTopLevelName h stmt
      let functionName = fst $ RT.name geist
      let baseStage = if SK.isMetaStmtKind stmtKind then 1 else 0
      let nameMapHandle' = NameMap.withCurrentTopLevelName (Just functionName) (H.nameMapHandle h)
      let h' = h {H.currentStage = baseStage, H.nameMapHandle = nameMapHandle'}
      let impParams = RT.extractParams $ RT.impParams geist
      let defaultParams = SE.extract $ fst $ RT.defaultParams geist
      let expParams = RT.extractParams $ RT.expParams geist
      let (_, codType) = RT.cod geist
      let m = RT.hint geist
      let isConstLike = RT.isConstLike geist
      let isDestinationPassing = RT.isDestinationPassing geist
      (impParams', hImp) <- discernTypeBinder h' impParams endLoc
      (expParams', hExp) <- discernBinder hImp expParams endLoc
      (defaultParams', hParams) <- discernDefaultParams hExp defaultParams endLoc
      codType' <- discernType hParams codType
      stmtKind' <- discernStmtKindTerm h' stmtKind m
      body' <- discern hParams body
      liftIO $ Tag.insertGlobalVar (H.tagHandle h') m functionName isConstLike m
      when (hintShouldSaveLocation m) $ do
        liftIO $ TopCandidate.insert (H.topCandidateHandle h') $ do
          TopCandidate {loc = hintLocation m, dd = functionName, kind = toCandidateKindTerm stmtKind'}
      liftIO $ forM_ impParams' $ Tag.insertBinder (H.tagHandle h')
      liftIO $ forM_ expParams' $ Tag.insertBinder (H.tagHandle h')
      liftIO $ forM_ (map fst defaultParams') $ Tag.insertBinder (H.tagHandle h')
      return [WeakStmtDefineTerm isConstLike isDestinationPassing stmtKind' m functionName impParams' expParams' defaultParams' codType' body']
    PostRawStmtDefineType _ stmtKind (RT.RawTypeDef {typeGeist, typeBody, typeEndLoc}) -> do
      registerTopLevelName h stmt
      let impParams = RT.extractParams $ RT.impParams typeGeist
      let defaultParams = SE.extract $ fst $ RT.defaultParams typeGeist
      let expParams = RT.extractParams $ RT.expParams typeGeist
      let (_, codType) = RT.cod typeGeist
      let m = RT.hint typeGeist
      let functionName = fst $ RT.name typeGeist
      let isConstLike = RT.isConstLike typeGeist
      let nameMapHandle' = NameMap.withCurrentTopLevelName (Just functionName) (H.nameMapHandle h)
      let h' = h {H.currentStage = 0, H.nameMapHandle = nameMapHandle'}
      (impParams', hImp) <- discernTypeBinder h' impParams typeEndLoc
      (expParams', hExp) <- discernTypeBinder hImp expParams typeEndLoc
      (defaultParams', hParams) <- discernTypeDefaultParams hExp defaultParams typeEndLoc
      codType' <- discernType hParams codType
      stmtKind' <- discernStmtKindType h' stmtKind
      body' <- discernType hParams typeBody
      liftIO $ Tag.insertGlobalVar (H.tagHandle h') m functionName isConstLike m
      when (hintShouldSaveLocation m) $ do
        liftIO $ TopCandidate.insert (H.topCandidateHandle h') $ do
          TopCandidate {loc = hintLocation m, dd = functionName, kind = toCandidateKindType stmtKind'}
      liftIO $ forM_ impParams' $ Tag.insertBinder (H.tagHandle h')
      liftIO $ forM_ expParams' $ Tag.insertBinder (H.tagHandle h')
      liftIO $ forM_ (map fst defaultParams') $ Tag.insertBinder (H.tagHandle h')
      return [WeakStmtDefineType isConstLike stmtKind' m functionName impParams' expParams' defaultParams' codType' body']
    PostRawStmtDefineResource _ m isActual (dd, _) (_, discarder) (_, copier) (_, resourceSize) _ -> do
      registerTopLevelName h stmt
      let nameMapHandle' = NameMap.withCurrentTopLevelName (Just dd) (H.nameMapHandle h)
      let h' = h {H.nameMapHandle = nameMapHandle'}
      unitType <- liftEither (locatorToTypeVar m coreUnit) >>= discernType h'
      resourceID <- liftIO $ Gensym.newCount (H.gensymHandle h')
      discarder' <- discern h' discarder
      copier' <- discern h' copier
      resourceSize' <- discern h' resourceSize
      liftIO $ Tag.insertGlobalVar (H.tagHandle h') m dd True m
      liftIO $ TopCandidate.insert (H.topCandidateHandle h') $ do
        TopCandidate {loc = hintLocation m, dd = dd, kind = Constant}
      return [WeakStmtDefineResource m isActual dd resourceID unitType discarder' copier' resourceSize']
    PostRawStmtTrope _ m (dd, _) tropeEntryList _ -> do
      registerTopLevelName h stmt
      let nameMapHandle' = NameMap.withCurrentTopLevelName (Just dd) (H.nameMapHandle h)
      let h' = h {H.nameMapHandle = nameMapHandle'}
      tropeEntryList' <- zipWithM (discernTropeEntry h' . DD.getKnotDD dd) [0 ..] $ SE.extract tropeEntryList
      liftIO $ Tag.insertGlobalVar (H.tagHandle h) m dd False m
      when (hintShouldSaveLocation m) $ do
        liftIO $ TopCandidate.insert (H.topCandidateHandle h) $ do
          TopCandidate {loc = hintLocation m, dd = dd, kind = Function}
      return [WeakStmtTrope m dd tropeEntryList']
    PostRawStmtRule kind m dd -> do
      registerTopLevelName h stmt
      liftIO $ NameMap.recordRuleParts (H.nameMapHandle h) dd
      liftIO $ Tag.insertGlobalVar (H.tagHandle h) m dd True m
      liftIO $ TopCandidate.insert (H.topCandidateHandle h) $ do
        TopCandidate {loc = hintLocation m, dd = dd, kind = Function}
      return [WeakStmtRule kind m dd]
    PostRawStmtNominal _ m geistList -> do
      geistList' <- forM (SE.extract geistList) $ \(tag, geist, endLoc) -> do
        NameMap.registerGeist (H.nameMapHandle h) tag geist
        geist' <- discernGeist h endLoc geist
        return (tag, geist')
      return [WeakStmtNominal m geistList']
    PostRawStmtForeign _ foreignList -> do
      let foreignList' = SE.extract foreignList
      ensureNoDuplicateForeignName h S.empty foreignList'
      foreignList'' <- mapM (mapM (discernType h)) foreignList'
      foreign' <- liftIO $ interpretForeign h foreignList''
      return [WeakStmtForeign foreign']
    PostRawStmtExpose _ exportList -> do
      exportList' <- mapM (discernExposeItem h) exportList
      return [WeakStmtExpose exportList']
    PostRawStmtNamespace m dd children -> do
      registerNamespaceName h m dd
      let h' = h {H.nsPath = DD.bodySegments dd}
      children' <- discernStmtList h' children
      return $ WeakStmtNamespace m dd : children'

discernTropeEntry :: H.Handle -> DD.DefiniteDescription -> RawTropeEntry -> App WeakTropeEntry
discernTropeEntry h helperName (RT.RawDef {geist, body = rawBody, endLoc}) = do
  let RT.RawGeist {hint = m, name = ((target, (rawTargetArgs, _)), _), isDestinationPassing} = geist
  targetName <- resolveTropeEntryTargetName h m target
  targetArgs <- mapM (discernType h) $ SE.extract rawTargetArgs
  (expParams, h') <- discernBinder h (RT.extractParams $ RT.expParams geist) endLoc
  (defaultParams, h'') <- discernBinder h' (map fst $ SE.extract $ fst $ RT.defaultParams geist) endLoc
  cod <- discernType h'' $ snd $ RT.cod geist
  body <- discern h'' rawBody
  return
    WeakTropeEntry
      { weakTropeEntryHint = m,
        weakTropeEntryTargetName = targetName,
        weakTropeEntryTargetArgs = targetArgs,
        weakTropeEntryExpParams = expParams,
        weakTropeEntryDefaultParams = defaultParams,
        weakTropeEntryIsDestinationPassing = isDestinationPassing,
        weakTropeEntryCodType = cod,
        weakTropeEntryBody = body,
        weakTropeEntryHelperName = helperName
      }

resolveTropeEntryTargetName :: H.Handle -> Hint -> Name -> App DD.DefiniteDescription
resolveTropeEntryTargetName h m name = do
  (dd, _) <- resolveName h m name
  tagOrNone <- liftIO $ NameMap.lookupTag (H.nameMapHandle h) dd
  if maybe False isTemplateTag tagOrNone
    then return dd
    else raiseError m $ "`" <> renderDD (H.modulePathMap h) dd <> "` is not a template"

discernGeist :: H.Handle -> Loc -> RT.RawNominalGeist DD.DefiniteDescription -> App (G.Geist WT.WeakType)
discernGeist h endLoc geist = do
  let impParams = RT.extractParams $ RT.impParams geist
  let defaultParams = map fst $ SE.extract $ fst $ RT.defaultParams geist
  let expParams = RT.extractParams $ RT.expParams geist
  (impParams', h') <- discernTypeBinder h impParams endLoc
  (expParams', h'') <- discernBinder h' expParams endLoc
  (defaultParams', h''') <- discernBinder h'' defaultParams endLoc
  forM_ (impParams' ++ expParams' ++ defaultParams') $ \(_, _, x, _) ->
    liftIO $ Unused.deleteVariable (H.unusedHandle h) x
  cod' <- discernType h''' $ snd $ RT.cod geist
  let m = RT.hint geist
  let dd = fst $ RT.name geist
  let kind = if RT.isConstLike geist then Constant else Function
  liftIO $ TopCandidate.insert (H.topCandidateHandle h) $ TopCandidate {loc = hintLocation m, dd = dd, kind = kind}
  return $
    G.Geist
      { hint = m,
        name = dd,
        isConstLike = RT.isConstLike geist,
        isDestinationPassing = RT.isDestinationPassing geist,
        impParams = impParams',
        defaultParams = defaultParams',
        expParams = expParams',
        cod = cod'
      }

registerTopLevelName :: H.Handle -> PostRawStmt -> App ()
registerTopLevelName h stmt = do
  let arrow = NameMap.getGlobalNames [stmt]
  forM_ arrow $ \(dd, (m, _, _)) -> ensureNotReservedByImport h m dd
  NameMap.insert (H.nameMapHandle h) arrow

registerNamespaceName :: H.Handle -> Hint -> DD.DefiniteDescription -> App ()
registerNamespaceName h m dd = do
  ensureNotReservedByImport h m dd
  NameMap.insert (H.nameMapHandle h) [(dd, (m, Nothing, GN.Namespace))]
  liftIO $ Tag.insertGlobalVar (H.tagHandle h) m dd (GN.getIsConstLike GN.Namespace) m

ensureNotReservedByImport :: H.Handle -> Hint -> DD.DefiniteDescription -> App ()
ensureNotReservedByImport h m dd = do
  case DD.bodySegments dd of
    [baseName] -> do
      bindingOrNone <- liftIO $ Locator.lookupImportBinding (H.locatorHandle h) baseName
      case bindingOrNone of
        Just (Locator.ImportedName _ _) ->
          raiseError m $
            "The name `" <> BN.reify baseName <> "` is already reserved by an import"
        Just (Locator.NamespaceView _ _) ->
          raiseError m $
            "The name `" <> BN.reify baseName <> "` is already used as an alias"
        Nothing ->
          return ()
    _ ->
      return ()

discernStmtKindTerm :: H.Handle -> RawStmtKindTerm DD.DefiniteDescription -> Hint -> App (SK.StmtKindTerm WT.WeakType)
discernStmtKindTerm h stmtKind m =
  case stmtKind of
    SK.Define ->
      return SK.Define
    SK.Inline ->
      return SK.Inline
    SK.Constant ->
      return SK.Constant
    SK.Template ->
      return SK.Template
    SK.DefineMeta ->
      return SK.DefineMeta
    SK.Main _ -> do
      unitType <- getUnitType h m
      return $ SK.Main unitType
    SK.DataIntro dataName dataParams consImpParams expConsParams discriminant -> do
      (dataParams', h') <- discernTypeBinder' h dataParams
      (consImpParams', h'') <- discernTypeBinder' h' consImpParams
      (expConsParams', h''') <- discernBinder' h'' expConsParams
      forM_ (dataParams' ++ consImpParams' ++ expConsParams') $ \(_, _, x, _) -> do
        liftIO $ Unused.deleteVariable (H.unusedHandle h''') x
      return $ SK.DataIntro dataName dataParams' consImpParams' expConsParams' discriminant

discernStmtKindType :: H.Handle -> RawStmtKindType -> App (SK.StmtKindType WT.WeakType)
discernStmtKindType h stmtKind =
  case stmtKind of
    SK.Alias ->
      return SK.Alias
    SK.Data dataName dataParams consInfoList isNominal -> do
      (dataParams', h') <- discernTypeBinder' h dataParams
      let discernConsInfo (savedHint, consInfo) = do
            (consImpParams', h'') <- discernTypeBinder' h' (DI.consImpParams consInfo)
            (consParams', _) <- discernBinder' h'' (DI.consParams consInfo)
            return (savedHint, consInfo {DI.consImpParams = consImpParams', DI.consParams = consParams'})
      consInfoList' <- mapM discernConsInfo consInfoList
      let consBinders = concatMap (\(_, consInfo) -> DI.consImpParams consInfo ++ DI.consParams consInfo) consInfoList'
      forM_ consBinders $ \(_, _, x, _) -> do
        liftIO $ Unused.deleteVariable (H.unusedHandle h') x
      forM_ dataParams' $ \(_, _, x, _) -> do
        liftIO $ Unused.deleteVariable (H.unusedHandle h') x
      return $ SK.Data dataName dataParams' consInfoList' isNominal

getUnitType :: H.Handle -> Hint -> App WT.WeakType
getUnitType h m = do
  unitType <- liftEither $ locatorToTypeVar m coreUnit
  discernType h unitType

toCandidateKindTerm :: SK.StmtKindTerm a -> CandidateKind
toCandidateKindTerm stmtKind =
  case stmtKind of
    SK.Define ->
      Function
    SK.Inline ->
      Function
    SK.Constant ->
      Function
    SK.Template ->
      Function
    SK.DefineMeta ->
      Function
    SK.Main {} ->
      Function
    SK.DataIntro {} ->
      Constructor

toCandidateKindType :: SK.StmtKindType a -> CandidateKind
toCandidateKindType stmtKind =
  case stmtKind of
    SK.Alias ->
      Function
    SK.Data {} ->
      Function

isLocalVar :: H.Handle -> Name -> Bool
isLocalVar h name =
  case name of
    Bare s ->
      isJust $ Map.lookup s (H.nameEnv h)
    _ ->
      False

discern :: H.Handle -> RT.RawTerm -> App WT.WeakTerm
discern h term =
  case term of
    m :< RT.Var {} ->
      discernBareName h m term
    m :< RT.VarGlobal {} ->
      discernBareName h m term
    m :< RT.PiIntro _ def -> do
      discernLambda h m def
    m :< RT.PiIntroFunction _ def -> do
      discernLambda h m def
    m :< RT.PiElim e _ mImpArgs isDestinationCall _ expArgs _ mDefaultArgs -> do
      discernPiElim h m isDestinationCall e mImpArgs expArgs mDefaultArgs
    m :< RT.PiElimImplicit name _ impArgs -> do
      if isLocalVar h name
        then do
          e' <- discern h $ m :< RT.Var name
          impArgs' <- mapM (discernType h) $ SE.extract impArgs
          return $ makeImplicitApplication m e' impArgs'
        else do
          (dd, (_, gn)) <- resolveName h m name
          ensureGlobalNotHeadOnly h m dd
          impArgs' <- mapM (discernType h) $ SE.extract impArgs
          func <- interpretGlobalName h m dd $ GN.disableConstLikeFlag gn
          specifiedCons <- specifyConstructorImpArgs h func impArgs'
          case specifiedCons of
            Just cons ->
              return cons
            Nothing ->
              return $ makeImplicitApplication m func impArgs'
    m :< RT.PiElimByKey name _ mImpArgs isDestinationCall _ kvs restArg -> do
      case restArg of
        Nothing ->
          discernPiElimByKeyPlain h m isDestinationCall name mImpArgs kvs
        Just restArg' -> do
          when isDestinationCall $
            raiseError m "A record update builds a constructor, so it takes no `@`"
          discernRecordUpdate h m name mImpArgs kvs restArg'
    m :< RT.PiElimRule name _ es -> do
      (dd, (_, gn)) <- resolveName h m name
      kind <- case gn of
        GN.Rule kind ->
          return kind
        _ ->
          raiseError m $ "`" <> renderDD (H.modulePathMap h) dd <> "` is not a rule"
      let leafDD = DD.getLeafDD dd
      let nodeDD = DD.getNodeDD dd
      let rootDD = DD.getRootDD dd
      leafGN <- resolveDefiniteDescription h m leafDD
      nodeGN <- resolveDefiniteDescription h m nodeDD
      rootGN <- resolveDefiniteDescription h m rootDD
      let size = m :< RT.Int (toInteger $ length es)
      let leafTM = m :< RT.piElim (RT.force (m :< RT.VarGlobal leafDD leafGN)) [size]
      let nodeTM = RT.force (m :< RT.VarGlobal nodeDD nodeGN)
      let rootTM = RT.force (m :< RT.VarGlobal rootDD rootGN)
      let quoteArg e@(me :< _) = me :< RT.CodeIntro CV.CodeVariantK [] [] (e, [])
      let args = map quoteArg $ SE.extract es
      let unquote e = m :< RT.CodeElim [] [] (e, [])
      case kind of
        RuleLeft -> do
          foldedTerm <- buildFoldLeft nodeTM (leafTM : args)
          discern h (unquote (m :< RT.piElim rootTM [foldedTerm]))
        RuleRight -> do
          foldedTerm <- buildFoldRight nodeTM (args ++ [leafTM])
          discern h (unquote (m :< RT.piElim rootTM [foldedTerm]))
    m :< RT.PiElimMeta name _ mImpArgs _ es _ mDefaultArgs -> do
      headTerm <-
        if isLocalVar h name
          then return $ m :< RT.Var name
          else do
            (dd, (_, gn)) <- resolveName h m name
            case gn of
              GN.Rule {} ->
                raiseError m $
                  "`" <> renderDD (H.modulePathMap h) dd <> "` is a rule and must be used with `::[...]`"
              _ ->
                return $ m :< RT.VarGlobal dd gn
      let quote e@(me :< _) = me :< RT.CodeIntro CV.CodeVariantK [] [] (e, [])
      let args = fmap (\e -> (quote e, False)) es
      let defaultArgs = mDefaultArgs <&> fmap (\(mx, k, c1, c2, e) -> (mx, k, c1, c2, quote e))
      discern h $ m :< RT.CodeElim [] [] (m :< RT.PiElim headTerm [] mImpArgs False [] args [] defaultArgs, [])
    m :< RT.PiElimMetaByKey name _ mImpArgs _ kvs -> do
      let quote (mx, k, c1, c2, e@(me :< _)) =
            RT.KeyValueArg
              { RT.kvHint = mx,
                RT.kvKey = k,
                RT.kvKeyComment = c1,
                RT.kvValueComment = c2,
                RT.kvPrevValue = Nothing,
                RT.kvValue = (me :< RT.CodeIntro CV.CodeVariantK [] [] (e, []), False)
              }
      let args = fmap quote kvs
      let call = m :< RT.PiElimByKey name [] mImpArgs False [] args Nothing
      discern h $ m :< RT.CodeElim [] [] (call, [])
    m :< RT.PiElimExact _ e -> do
      e' <- discernHead h e
      return $ m :< WT.PiElimExact e'
    m :< RT.DataIntro attr consName dataArgs consImpArgs consArgs -> do
      dataArgs' <- mapM (discernType h) dataArgs
      consImpArgs' <- mapM (discernType h) consImpArgs
      consArgs' <- mapM (discern h) consArgs
      return $ m :< WT.DataIntro attr consName dataArgs' consImpArgs' consArgs'
    m :< RT.DataElim _ isNoetic es patternMatrix -> do
      let es' = SE.extract es
      let ms = map (\(me :< _) -> me) es'
      os <- liftIO $ mapM (const $ Gensym.newIdentFromText (H.gensymHandle h) "match") es' -- os: occurrences
      es'' <- mapM (discern h >=> liftIO . castFromNoemaIfNecessary h isNoetic) es'
      ts <- liftIO $ mapM (const $ WT.createTypeHole (H.gensymHandle h) m []) es''
      patternMatrix' <- discernPatternMatrix h $ SE.extract patternMatrix
      ensurePatternMatrixSanity h patternMatrix'
      let os' = zip ms os
      decisionTree <- compilePatternMatrix h isNoetic (V.fromList os') patternMatrix'
      return $ m :< WT.DataElim isNoetic (zip3 os es'' ts) decisionTree
    m :< RT.BoxIntro _ _ mxs (body, _) -> do
      ensureRuntimeStage m h "`box`"
      xsOuter <- forM (SE.extract mxs) $ \(mx, k, x) -> do
        (mDef, (mUse, x')) <- discernIdent mx h x
        return (mDef, (mUse, k, x'))
      xets <- liftIO $ discernNoeticVarList h True xsOuter
      let innerLayer = H.currentLayer h - 1
      let innerStage = H.currentStage h
      let xsInner = map (\((mx, _, x, _), _) -> (mx, x)) xets
      let innerAddition = map (\(mx, x) -> (Ident.toText x, (mx, x, innerLayer, innerStage))) xsInner
      hInner <- liftIO $ H.extendByNameBindings (h {H.currentLayer = innerLayer}) VDK.Borrowed innerAddition
      body' <- discern hInner body
      return $ m :< WT.BoxIntro xets body'
    m :< RT.BoxIntroLift _ _ (body, _) -> do
      ensureRuntimeStage m h "`lift`"
      body' <- discern h body
      return $ m :< WT.BoxIntroLift Nothing body'
    m :< RT.EmbedIntro _ _ (body, _) -> do
      ensureRuntimeStage m h "`embed`"
      body' <- discern h body
      return $ m :< WT.EmbedIntro body'
    m :< RT.BoxElim nv mustIgnoreRelayedVars _ (mx, pat, c1, c2, t) _ mys _ e1 _ startLoc _ e2 endLoc -> do
      ensureRuntimeStage m h "`letbox`"
      case nv of
        VariantK ->
          unless (SE.isEmpty mys) $ raiseError m "`on` cannot be used with: `letbox`"
        VariantT ->
          return ()
      tmp <- liftIO $ Gensym.newTextFromText (H.gensymHandle h) "tmp"
      let mxt = (mx, VK.normal, tmp, c1, c2, t)
      let m' = blur m
      let patParam = (mx, pat, [], [], t)
      let e2' = m' :< RT.Let (LetKind.Plain False) [] patParam [] [] (m' :< RT.Var (Bare tmp)) [] startLoc [] e2 endLoc
      -- inner
      ysOuter <- forM (SE.extract mys) $ \(my, k, y) -> do
        (mDef, (mUse, y')) <- discernIdent my h y
        return (mDef, (mUse, k, y'))
      yetsInner <- liftIO $ discernNoeticVarList h True $ map withoutCopyMark ysOuter
      let innerLayer = H.currentLayer h + layerOffset nv
      let innerStage = H.currentStage h
      let innerKinds = map (\(_, (_, k, _)) -> k) ysOuter
      let ysInner = zipWith (\k ((myUse, _, y, myDef :< _), _) -> (myDef, (myUse, k, y))) innerKinds yetsInner
      let innerAddition = map (\(_, (myUse, _, y)) -> (Ident.toText y, (myUse, y, innerLayer, innerStage))) ysInner
      hInner <- liftIO $ H.extendByNameBindings (h {H.currentLayer = innerLayer}) VDK.Borrowed innerAddition
      e1' <- discern hInner e1
      -- cont
      yetsCont <- liftIO $ discernNoeticVarList h False ysInner
      let ysCont = map (\((myUse, _, y, _), _) -> (myUse, y)) yetsCont
      let contLayer = H.currentLayer h
      let contStage = H.currentStage h
      let contAddition = map (\(myUse, y) -> (Ident.toText y, (myUse, y, contLayer, contStage))) ysCont
      hCont <- liftIO $ H.extendByNameBindings h VDK.Relayed contAddition
      -- A rebound `on`-variable is an ordinary owned value like any other.
      (mxt', e2'') <- discernBinderWithBody' hCont mxt startLoc endLoc e2'
      when mustIgnoreRelayedVars $ do
        forM_ ysCont $ \(_, y) -> liftIO (Unused.deleteVariable (H.unusedHandle h) y)
      return $ m :< WT.BoxElim yetsInner mxt' e1' yetsCont e2''
    m :< RT.CodeIntro codeVariant _ _ (body, _) -> do
      let innerStage = H.currentStage h - CV.getStageOffset codeVariant
      let hInner = h {H.currentStage = innerStage}
      body' <- discern hInner body
      let code = m :< WT.CodeIntro codeVariant body'
      ensureLayerClosedness "code" m h code
      return code
    m :< RT.CodeElim _ _ (body, _) -> do
      let innerStage = H.currentStage h + 1
      let hInner = h {H.currentStage = innerStage}
      body' <- discern hInner body
      return $ m :< WT.CodeElim body'
    m :< RT.TauIntro _ (_, (ty, _)) -> do
      ty' <- discernType h ty
      return $ m :< WT.TauIntro ty'
    m :< RT.TauElim _ (mx, k, x, _) _ e1 _ _ _ e2 _ -> do
      e1' <- discern h e1
      x' <- liftIO $ Gensym.newIdentFromText (H.gensymHandle h) x
      h' <- extendTypeVar h mx x'
      e2' <- discern h' e2
      return $ m :< WT.TauElim (mx, k, x') e1' e2'
    m :< RT.Embody e -> do
      ensureRuntimeStage m h "`*`"
      let m' = blur m
      let loc = hintLocation m
      tmpName <- liftIO $ Gensym.newTextFromText (H.gensymHandle h) "tmp-embody"
      outName <- liftIO $ Gensym.newTextFromText (H.gensymHandle h) "tmp-embody-out"
      tmpType <- liftIO $ RT.createTypeHole (H.gensymHandle h) m'
      outType <- liftIO $ RT.createTypeHole (H.gensymHandle h) m'
      let tmpSeries = SE.fromListWithComment Nothing SE.Comma [([], ((m', VK.normal, tmpName), []))]
      let boxIntro = m' :< RT.BoxIntro [] [] tmpSeries (m' :< RT.Var (Bare tmpName), [])
      let outParam = (m', RP.Var VK.normal (Bare outName), [], [], outType)
      let letboxT =
            m
              :< RT.BoxElim
                VariantT
                False
                []
                outParam
                []
                (SE.emptySeries Nothing SE.Comma)
                []
                boxIntro
                []
                loc
                []
                (m' :< RT.Var (Bare outName))
                loc
      discern h $ bind loc loc (m', VK.normal, tmpName, [], [], tmpType) e letboxT
    m :< RT.Let letKind _ (mx, pat, c1, c2, t) _ _ e1 _ startLoc _ e2 endLoc -> do
      discernLet h m letKind (mx, pat, c1, c2, t) e1 e2 startLoc endLoc
    m :< RT.LetOn letKind _ pat _ mys _ e1@(m1 :< _) _ startLoc _ e2 endLoc -> do
      ensureRuntimeStage m h "`on`"
      case letKind of
        LetKind.Plain mustIgnoreRelayedVars -> do
          let e1' = m :< RT.BoxIntroLift [] [] (e1, [])
          discern h $ m :< RT.BoxElim VariantT mustIgnoreRelayedVars [] pat [] mys [] e1' [] startLoc [] e2 endLoc
        LetKind.Noetic -> do
          raiseError m $ "`on` cannot be used with: `" <> LetKind.toText letKind <> "`"
        LetKind.Bind -> do
          raiseError m $ "`on` cannot be used with: `" <> LetKind.toText letKind <> "`"
        LetKind.Try -> do
          let m1' = blur m1
          tmpType <- liftIO $ RT.createTypeHole (H.gensymHandle h) m1'
          tmpVar <- liftIO $ Bare <$> Gensym.newTextFromText (H.gensymHandle h) "tmp"
          let m' = blur m
          discern h $
            m
              :< RT.LetOn
                (LetKind.Plain False)
                []
                (m1', RP.Var VK.normal tmpVar, [], [], tmpType)
                []
                mys
                []
                e1
                []
                startLoc
                []
                (m' :< RT.Let LetKind.Try [] pat [] [] (m' :< RT.Var tmpVar) [] startLoc [] e2 endLoc)
                endLoc
    m :< RT.LetRec kind _ def _ startLoc _ cont endLoc -> do
      discernLetRec h m kind def startLoc cont endLoc
    m :< RT.Pin _ mxt@(mx, _k, x, _, _, t) _ mys _ e1 _ startLoc _ e2@(m2 :< _) endLoc -> do
      let m2' = blur m2
      let x' = SE.fromListWithComment Nothing SE.Comma [([], ((mx, VK.normal, x), []))]
      resultType <- liftIO $ RT.createTypeHole (H.gensymHandle h) m2'
      resultVar <- liftIO $ Bare <$> Gensym.newTextFromText (H.gensymHandle h) "tmp-pin"
      let resultParam = (m2', RP.Var VK.normal resultVar, [], [], resultType)
      let resultTerm = m2' :< RT.Var resultVar
      let pinnedLet = m :< RT.LetOn (LetKind.Plain True) [] resultParam [] x' [] e2 [] startLoc [] resultTerm endLoc
      let isNoetic = not $ null $ SE.extract mys
      if isNoetic
        then do
          let mxt' = (mx, RP.Var VK.normal (Bare x), [], [], t)
          let outerLet cont = m :< RT.LetOn (LetKind.Plain False) [] mxt' [] mys [] e1 [] startLoc [] cont endLoc
          discern h $ outerLet pinnedLet
        else do
          discern h $ bind startLoc endLoc mxt e1 pinnedLet
    m :< RT.Invoke _ tropeSeries _ body -> do
      ensureRuntimeStage m h "`invoke`"
      tropeNames <- mapM (resolveTropeName h) $ SE.extract tropeSeries
      body' <- discern h body
      return $ m :< WT.Invoke tropeNames body'
    m :< RT.RuneIntro r -> do
      return $ m :< WT.Prim (WPV.Rune r)
    m :< RT.Magic _ magic -> do
      magic' <- discernMagic h m magic
      return $ m :< WT.Magic magic'
    m :< RT.Annotation remarkLevel annot e -> do
      e' <- discern h e
      case annot of
        AN.Type _ ->
          return $ m :< WT.Annotation remarkLevel (AN.Type (doNotCare m)) e'
    m :< RT.If ifClause elseIfClauseList (_, (elseBody, _)) -> do
      let (ifCond, ifBody) = RT.extractFromKeywordClause ifClause
      discern h =<< desugarIf h m ifCond ifBody (getElseBranch m elseIfClauseList elseBody)
    m :< RT.Seq (e1, _) _ e2 -> do
      unusedVar <- liftIO $ Gensym.newAnonymousText (H.gensymHandle h)
      unit <- liftEither $ locatorToTypeVar m coreUnit
      discern h $ bind fakeLoc fakeLoc (m, VK.normal, unusedVar, [], [], unit) e1 e2
    m :< RT.SeqEnd e1 -> do
      unusedVar <- liftIO $ Gensym.newAnonymousText (H.gensymHandle h)
      unit <- liftEither $ locatorToTypeVar m coreUnit
      unitUnit <- liftEither $ locatorToVarGlobal m coreUnitUnit
      discern h $ bind fakeLoc fakeLoc (m, VK.normal, unusedVar, [], [], unit) e1 unitUnit
    m :< RT.When whenClause -> do
      let (whenCond, whenBody) = RT.extractFromKeywordClause whenClause
      unitUnit <- liftEither $ locatorToVarGlobal m coreUnitUnit
      discern h =<< desugarIf h m whenCond whenBody unitUnit
    m :< RT.Admit -> do
      let messageText = "Admitted: " <> T.pack (showFilePos m)
      if isCompileStage h
        then do
          message' <- discern h $ m :< RT.String messageText
          let body = m :< WT.Magic (M.WeakMagic $ M.CompileError message')
          return $ m :< WT.Annotation L.Warning (AN.Type (doNotCare m)) body
        else do
          let message' = m :< RT.String (messageText <> "\n")
          panic <- liftEither $ locatorToVarGlobal m coreDebugPanic
          discern h $ asOpaqueValue $ m :< RT.Annotation L.Warning (AN.Type ()) (m :< RT.piElim panic [message'])
    m :< RT.Introspect _ key _ clauseList -> do
      (value, valueSet) <- getIntrospectiveValue h m key
      ensureIntrospectiveClauseSanity valueSet S.empty $ SE.extract clauseList
      (clause, droppedClauses) <- splitIntrospectiveClauses m value $ SE.extract clauseList
      mapM_ (markDroppedClause (discern h)) droppedClauses
      discern h clause
    m :< RT.Static _ mKey staticItem -> do
      case staticItem of
        RT.StaticFileKey key -> do
          contentOrNone <- liftIO $ Locator.getStaticFileContent (H.locatorHandle h) key
          case contentOrNone of
            Just (path, content) -> do
              liftIO $ Unused.deleteStaticFile (H.unusedHandle h) key
              liftIO $ Tag.insertStaticFile (H.tagHandle h) mKey key (newSourceHint path)
              ensureStringLiteralTypes h m
              coreModuleID <- Alias.resolveModuleAlias (H.aliasHandle h) m coreModuleAlias
              hole <- liftIO $ WT.createTypeHole (H.gensymHandle h) m []
              return $ m :< WT.Prim (WPV.String coreModuleID hole content)
            Nothing ->
              raiseError m $ "No such static file is defined: `" <> key <> "`"
    m :< RT.String str -> do
      case parseBytes str of
        Left reason ->
          raiseError m $ "Could not interpret the following as a string: " <> str <> "\nReason: " <> reason
        Right bytes -> do
          ensureStringLiteralTypes h m
          coreModuleID <- Alias.resolveModuleAlias (H.aliasHandle h) m coreModuleAlias
          hole <- liftIO $ WT.createTypeHole (H.gensymHandle h) m []
          return $ m :< WT.Prim (WPV.String coreModuleID hole bytes)
    m :< RT.With withClause -> do
      let (binder, body) = RT.extractFromKeywordClause withClause
      let withBody e = m :< RT.With (([], (binder, [])), ([], (e, [])))
      let withELBody (c1, (branch, c2)) =
            (c1, (withBody branch, c2))
      let withKeywordBody ((c1, (cond, c2)), (c3, (branch, c4))) =
            ((c1, (cond, c2)), (c3, (withBody branch, c4)))
      let withPatternRowBody (patArgs, c, branch) =
            (patArgs, c, withBody branch)
      case body of
        mLet :< RT.Let letKind c1 mxt@(mPat, pat, c2, c3, t) c c4 e1 c5 startLoc c6 e2 endLoc -> do
          let e1' = withBody e1
          let e2' = withBody e2
          case letKind of
            LetKind.Bind -> do
              tmpVar <- liftIO $ Gensym.newAnonymousText (H.gensymHandle h)
              (k, x, e2'') <- modifyLetContinuation h (mPat, pat) False e2'
              let m' = blur m
              dom <- liftIO $ RT.createTypeHole (H.gensymHandle h) m'
              cod <- liftIO $ RT.createTypeHole (H.gensymHandle h) m'
              discern h $
                bind'
                  False
                  startLoc
                  endLoc
                  (mPat, VK.normal, tmpVar, c2, c3, dom)
                  e1'
                  ( m
                      :< RT.piElim
                        binder
                        [ m' :< RT.Var (Bare tmpVar),
                          RT.lam
                            startLoc
                            m'
                            [((mPat, k, x, c2, c3, t), c)]
                            cod
                            e2''
                        ]
                  )
            _ -> do
              discern h $ mLet :< RT.Let letKind c1 mxt c c4 e1' c5 startLoc c6 e2' endLoc
        mLet :< RT.LetOn letKind c1 mxt c2 mys c3 e1 c4 startLoc c5 e2 endLoc -> do
          let e1' = withBody e1
          let e2' = withBody e2
          discern h $ mLet :< RT.LetOn letKind c1 mxt c2 mys c3 e1' c4 startLoc c5 e2' endLoc
        mLetRec :< RT.LetRec kind c1 def c2 startLoc c3 cont endLoc -> do
          discern h $ mLetRec :< RT.LetRec kind c1 def c2 startLoc c3 (withBody cont) endLoc
        mTau :< RT.TauElim c1 mxt c2 e1 c3 startLoc c4 e2 endLoc -> do
          let e1' = withBody e1
          let e2' = withBody e2
          discern h $ mTau :< RT.TauElim c1 mxt c2 e1' c3 startLoc c4 e2' endLoc
        mBox :< RT.BoxElim nesVariant mustIgnoreRelayedVars c1 mxt c2 mys c3 e1 c4 startLoc c5 e2 endLoc -> do
          let e1' = withBody e1
          let e2' = withBody e2
          discern h $
            mBox :< RT.BoxElim nesVariant mustIgnoreRelayedVars c1 mxt c2 mys c3 e1' c4 startLoc c5 e2' endLoc
        mSeq :< RT.Seq (e1, c1) c2 e2 -> do
          let e1' = withBody e1
          let e2' = withBody e2
          discern h $ mSeq :< RT.Seq (e1', c1) c2 e2'
        mPin :< RT.Pin c1 mxt c2 mys c3 e1 c4 startLoc c5 e2 endLoc -> do
          let e1' = withBody e1
          let e2' = withBody e2
          discern h $ mPin :< RT.Pin c1 mxt c2 mys c3 e1' c4 startLoc c5 e2' endLoc
        mIf :< RT.If ifClause elseIfClauseList elseBody -> do
          let ifClause' = withKeywordBody ifClause
          let elseIfClauseList' = map withKeywordBody elseIfClauseList
          let elseBody' = withELBody elseBody
          discern h $ mIf :< RT.If ifClause' elseIfClauseList' elseBody'
        mWhen :< RT.When whenClause -> do
          let whenClause' = withKeywordBody whenClause
          discern h $ mWhen :< RT.When whenClause'
        mDataElim :< RT.DataElim c isNoetic es patternRowList -> do
          let patternRowList' = fmap withPatternRowBody patternRowList
          discern h $ mDataElim :< RT.DataElim c isNoetic es patternRowList'
        _ :< RT.Brace _ (e, _) -> do
          discern h $ withBody e
        _ ->
          discern h body
    _ :< RT.Brace _ (e, _) ->
      discern h e
    m :< RT.Int i -> do
      let intType = m :< WT.PrimType (PT.Int slotIntSize)
      return $ m :< WT.Prim (WPV.Int intType i)

discernExposeItem :: H.Handle -> RawExposeItem -> App (Hint, DD.DefiniteDescription, EN.ExternalName)
discernExposeItem h (RawExposeItem m (name, _) asClause) = do
  (dd, (_, gn)) <- resolveName h m name
  case gn of
    GN.TopLevelFuncTerm _ isConstLike _
      | not isConstLike -> do
          let currentGlobalLocator = Locator.getCurrentGlobalLocator (H.locatorHandle h)
          unless (DD.strictGlobalLocator dd == currentGlobalLocator) $
            raiseError m "The target of this `expose` is not defined in this file"
          ensureGlobalNotHeadOnly h m dd
          let extName =
                case asClause of
                  Just (_, (ext, _)) ->
                    ext
                  Nothing ->
                    EN.ExternalName $ DD.localLocator dd
          mDecl <- liftIO $ PreDecl.lookup (H.preDeclHandle h) extName
          when (isJust mDecl) $ do
            raiseError m $ "`" <> EN.reify extName <> "` is already declared as a foreign function"
          liftIO $ PreDecl.insertExposed (H.preDeclHandle h) extName m
          return (m, dd, extName)
    _ ->
      raiseError m $ "`" <> renderDD (H.modulePathMap h) dd <> "` is not a function"

resolveTropeName :: H.Handle -> (Hint, Name) -> App DD.DefiniteDescription
resolveTropeName h (m, name) = do
  (dd, (_, gn)) <- resolveName h m name
  case gn of
    GN.Trope ->
      return dd
    _ ->
      raiseError m $ "`" <> renderDD (H.modulePathMap h) dd <> "` is not a trope"

discernType :: H.Handle -> RT.RawType -> App WT.WeakType
discernType h ty =
  case ty of
    m :< RT.Tau ->
      return $ m :< WT.Tau
    m :< RT.TypeHole k ->
      return $ m :< WT.TypeHole k []
    m :< RT.TyVar name -> do
      case name of
        Bare s
          | Just (mDef, name', _, _) <- Map.lookup s (H.typeNameEnv h) -> do
              liftIO $ Unused.deleteVariable (H.unusedHandle h) name'
              liftIO $ Tag.insertLocalVar (H.tagHandle h) m name' mDef
              return $ m :< WT.TyVar name'
        _ -> do
          (dd, (_, gn)) <- resolveTypeName h m name
          interpretGlobalTypeName h m dd gn
    m :< RT.TyApp t _ args -> do
      t' <- discernType h t
      args' <- mapM (discernType h) $ SE.extract args
      return $ m :< WT.TyApp t' args'
    m :< RT.Pi impParams expParams defaultParams rawPiKind _ t endLoc -> do
      let impParamsBase = RT.extractParams impParams
      let defaultParamsBase = SE.extract $ fst defaultParams
      (impParams', h') <- discernTypeBinder h impParamsBase endLoc
      (expParams', _) <- discernBinder h' (RT.extractParams expParams) endLoc
      (defaultParams', _) <- discernBinder h' defaultParamsBase endLoc
      t' <- discernType h' t
      forM_ (impParams' ++ expParams' ++ defaultParams') $ \(_, _, x, _) ->
        liftIO (Unused.deleteVariable (H.unusedHandle h') x)
      let piKind =
            case rawPiKind of
              RT.PiNormal ->
                PK.normal
              RT.PiDestinationPassing ->
                PK.DestinationPassing False
              RT.PiDataIntro ->
                PK.normal
      return $ m :< WT.Pi piKind impParams' expParams' defaultParams' t'
    m :< RT.Data attr dataName es -> do
      es' <- mapM (discernType h) es
      return $ m :< WT.Data attr dataName es'
    m :< RT.Box t -> do
      t' <- discernType h t
      return $ m :< WT.Box t'
    m :< RT.BoxNoema t -> do
      t' <- discernType h t
      return $ m :< WT.BoxNoema t'
    m :< RT.Embed t -> do
      t' <- discernType h t
      return $ m :< WT.Embed t'
    m :< RT.Code t -> do
      t' <- discernType h t
      return $ m :< WT.Code t'
    m :< RT.Rune ->
      return $ m :< WT.PrimType PT.Rune
    m :< RT.Pointer ->
      return $ m :< WT.PrimType PT.Pointer
    m :< RT.Void ->
      return $ m :< WT.Void
    m :< RT.Option t -> do
      eitherType <- liftEither $ locatorToTypeVar m coreEither
      unitType <- liftEither $ locatorToTypeVar m coreUnit
      eitherType' <- discernType h eitherType
      unitType' <- discernType h unitType
      t' <- discernType h t
      return $ m :< WT.TyApp eitherType' [unitType', t']
    _ :< RT.TyBrace _ (t, _) ->
      discernType h t
    m :< RT.TyIntrospect _ key _ clauseList -> do
      (value, valueSet) <- getIntrospectiveValue h m key
      ensureIntrospectiveClauseSanity valueSet S.empty $ SE.extract clauseList
      (clause, droppedClauses) <- splitIntrospectiveClauses m value $ SE.extract clauseList
      mapM_ (markDroppedClause (discernType h)) droppedClauses
      discernType h clause

type ShouldInsertTagInfo =
  Bool

discernNoeticVarList ::
  H.Handle ->
  ShouldInsertTagInfo ->
  [(Hint, (Hint, VK.VarKind, Ident))] ->
  IO [(BinderF WT.WeakType, WT.WeakTerm)]
discernNoeticVarList h mustInsertTagInfo xsOuter = do
  forM xsOuter $ \(mDef, (mUse, k, outerVar)) -> do
    xInner <- Gensym.newIdentFromIdent (H.gensymHandle h) outerVar
    t <- WT.createTypeHole (H.gensymHandle h) mUse []
    when mustInsertTagInfo $ do
      Tag.insertLocalVar (H.tagHandle h) mUse (H.getSymbolOwner h outerVar) mDef
    return ((mUse, k, xInner, t), mDef :< WT.Var outerVar)

withoutCopyMark :: (Hint, (Hint, VK.VarKind, Ident)) -> (Hint, (Hint, VK.VarKind, Ident))
withoutCopyMark (mDef, (mUse, _, y)) =
  (mDef, (mUse, VK.normal, y))

discernMagic :: H.Handle -> Hint -> RT.RawMagic -> App (M.WeakMagic WT.WeakType WT.WeakType WT.WeakTerm)
discernMagic h m magic =
  case magic of
    RT.Cast _ (_, (from, _)) (_, (to, _)) (_, (e, _)) _ -> do
      from' <- discernType h from
      to' <- discernType h to
      e' <- discern h e
      return $ M.WeakMagic $ M.LowMagic $ LM.Cast from' to' e'
    RT.Store _ (_, (t, _)) (_, (value, _)) (_, (pointer, _)) _ -> do
      ensureRuntimeStage m h "`magic store`"
      t' <- discernType h t
      unit <- liftEither (locatorToTypeVar m coreUnit) >>= discernType h
      value' <- discern h value
      pointer' <- discern h pointer
      return $ M.WeakMagic $ M.LowMagic $ LM.Store t' unit value' pointer'
    RT.Load _ (_, (t, _)) (_, (pointer, _)) _ -> do
      ensureRuntimeStage m h "`magic load`"
      t' <- discernType h t
      pointer' <- discern h pointer
      return $ M.WeakMagic $ M.LowMagic $ LM.Load t' pointer'
    RT.Shift _ (_, (pointer, _)) (_, (offset, _)) _ -> do
      ensureRuntimeStage m h "`magic shift`"
      pointer' <- discern h pointer
      offset' <- discern h offset
      return $ M.WeakMagic $ M.LowMagic $ LM.Shift pointer' offset'
    RT.Alloca _ (_, (t, _)) (_, (size, _)) _ -> do
      ensureRuntimeStage m h "`magic alloca`"
      t' <- discernType h t
      size' <- discern h size
      return $ M.WeakMagic $ M.LowMagic $ LM.Alloca t' size'
    RT.Calloc _ (_, (num, _)) (_, (size, _)) _ -> do
      ensureRuntimeStage m h "`magic calloc`"
      sizeType <- liftEither (locatorToTypeVar m coreCSize) >>= discernType h
      num' <- discern h num
      size' <- discern h size
      return $ M.WeakMagic $ M.Calloc sizeType num' size'
    RT.Malloc _ (_, (size, _)) _ -> do
      ensureRuntimeStage m h "`magic malloc`"
      sizeType <- liftEither (locatorToTypeVar m coreCSize) >>= discernType h
      size' <- discern h size
      return $ M.WeakMagic $ M.Malloc sizeType size'
    RT.MallocOpaque _ (_, (size, _)) _ -> do
      ensureRuntimeStage m h "`magic malloc-opaque`"
      sizeType <- liftEither (locatorToTypeVar m coreCSize) >>= discernType h
      size' <- discern h size
      return $ M.WeakMagic $ M.MallocOpaque sizeType size'
    RT.Realloc _ (_, (ptr, _)) (_, (size, _)) _ -> do
      ensureRuntimeStage m h "`magic realloc`"
      sizeType <- liftEither (locatorToTypeVar m coreCSize) >>= discernType h
      ptr' <- discern h ptr
      size' <- discern h size
      return $ M.WeakMagic $ M.Realloc sizeType ptr' size'
    RT.Free _ (_, (ptr, _)) _ -> do
      ensureRuntimeStage m h "`magic free`"
      unitType <- liftEither (locatorToTypeVar m coreUnit) >>= discernType h
      ptr' <- discern h ptr
      return $ M.WeakMagic $ M.Free unitType ptr'
    RT.External _ mUse funcName _ args varArgsOrNone -> do
      ensureRuntimeStage m h "`magic external`"
      mDef <- PreDecl.lookupOrError (H.preDeclHandle h) m funcName
      liftIO $ Tag.insertExternalName (H.tagHandle h) mUse funcName mDef
      liftIO $ Unused.deleteForeign (H.unusedHandle h) funcName
      let domList = []
      let cod = FCT.Void
      args' <- mapM (discern h) $ SE.extract args
      varArgs' <- case varArgsOrNone of
        Nothing ->
          return []
        Just (_, varArgs) ->
          forM (SE.extract varArgs) $ \(_, t, _, arg) -> do
            arg' <- discern h arg
            t' <- discernType h t
            return (arg', t')
      return $ M.WeakMagic $ M.LowMagic $ LM.External domList cod funcName args' varArgs'
    RT.Global _ mUse name -> do
      ensureRuntimeStage m h "`magic external`"
      mDef <- PreDecl.lookupOrError (H.preDeclHandle h) m name
      liftIO $ Tag.insertExternalName (H.tagHandle h) mUse name mDef
      liftIO $ Unused.deleteForeign (H.unusedHandle h) name
      return $ M.WeakMagic $ M.LowMagic $ LM.Global name (m :< WT.Tau)
    RT.OpaqueValue _ (_, (e, _)) -> do
      ensureRuntimeStage m h "`magic opaque-value`"
      e' <- discern h e
      return $ M.WeakMagic $ M.LowMagic $ LM.OpaqueValue e'
    RT.CallType _ (_, (func, _)) (_, (arg1, _)) (_, (arg2, _)) (_, (arg3, _)) _ -> do
      ensureRuntimeStage m h "`magic call-type`"
      func' <- discern h func
      arg1' <- discern h arg1
      arg2' <- discern h arg2
      arg3' <- discern h arg3
      return $ M.WeakMagic $ M.LowMagic $ LM.CallType func' arg1' arg2' arg3'
    RT.InspectType _ (_, (typeExpr, _)) _ -> do
      ensureCompileStage m h "`magic inspect-type`"
      coreModuleID <- Alias.resolveModuleAlias (H.aliasHandle h) m coreModuleAlias
      typeValueVar <- liftEither $ locatorToTypeVar m coreTypeValueTypeValue
      typeValueExpr <- discernType h typeValueVar
      typeExpr' <- discernType h typeExpr
      return $ M.WeakMagic $ M.InspectType coreModuleID typeValueExpr typeExpr'
    RT.EqType _ (_, (typeExpr1, _)) (_, (typeExpr2, _)) _ -> do
      ensureCompileStage m h "`magic eq-type`"
      coreModuleID <- Alias.resolveModuleAlias (H.aliasHandle h) m coreModuleAlias
      typeExpr1' <- discernType h typeExpr1
      typeExpr2' <- discernType h typeExpr2
      return $ M.WeakMagic $ M.EqType coreModuleID typeExpr1' typeExpr2'
    RT.ShowType _ (_, (typeExpr, _)) _ -> do
      ensureCompileStage m h "`magic show-type`"
      typeExpr' <- discernType h typeExpr
      return $ M.WeakMagic $ M.ShowType typeExpr'
    RT.TextCons _ (_, (rune, _)) (_, (text, _)) _ -> do
      ensureCompileStage m h "`magic text-cons`"
      rune' <- discern h rune
      text' <- discern h text
      return $ M.WeakMagic $ M.TextCons rune' text'
    RT.TextUncons _ (_, (text, _)) _ -> do
      ensureCompileStage m h "`magic text-uncons`"
      moduleID <- Alias.resolveModuleAlias (H.aliasHandle h) m coreModuleAlias
      text' <- discern h text
      return $ M.WeakMagic $ M.TextUncons moduleID text'
    RT.MakeSwitch _ (_, (key, _)) (_, (fallback, _)) (_, (clauses, _)) _ -> do
      ensureCompileStage m h "`magic make-switch`"
      moduleID <- Alias.resolveModuleAlias (H.aliasHandle h) m coreModuleAlias
      key' <- discern h key
      fallback' <- discern h fallback
      clauses' <- discern h clauses
      return $ M.WeakMagic $ M.MakeSwitch moduleID key' fallback' clauses'
    RT.FreeVariables _ (_, (code, _)) _ -> do
      ensureCompileStage m h "`magic free-variables`"
      ensureCodeVariableType h m
      moduleID <- Alias.resolveModuleAlias (H.aliasHandle h) m coreModuleAlias
      code' <- discern h code
      return $ M.WeakMagic $ M.FreeVariables moduleID code'
    RT.CompileError _ (_, (msg, _)) _ -> do
      ensureCompileStage m h "`magic compile-error`"
      msg' <- discern h msg
      return $ M.WeakMagic $ M.CompileError msg'
    RT.GetOriginFileName {} -> do
      ensureCompileStage m h "`magic get-origin-file-name`"
      return $ M.WeakMagic M.GetOriginFileName
    RT.GetOriginLine {} -> do
      ensureCompileStage m h "`magic get-origin-line`"
      return $ M.WeakMagic M.GetOriginLine
    RT.GetOriginColumn {} -> do
      ensureCompileStage m h "`magic get-origin-column`"
      return $ M.WeakMagic M.GetOriginColumn

modifyLetContinuation ::
  H.Handle ->
  (Hint, RP.RawPattern) ->
  N.IsNoetic ->
  RT.RawTerm ->
  App (VK.VarKind, RawIdent, RT.RawTerm)
modifyLetContinuation h pat isNoetic cont@(mCont :< _) =
  case pat of
    (m, RP.Var k (Bare x))
      | not (isConsName x) -> do
          when (isNumericLike x) $ do
            raiseError m $ "`" <> x <> "` reads as a numeric literal and cannot be used as a name"
          return (k, x, cont)
    _ -> do
      tmp <- liftIO $ Gensym.newAnonymousText (H.gensymHandle h)
      return
        ( VK.normal,
          tmp,
          mCont
            :< RT.DataElim
              []
              isNoetic
              (SE.fromList'' [mCont :< RT.Var (Bare tmp)])
              (SE.fromList SE.Brace SE.Bar [(SE.fromList'' [pat], [], cont)])
        )

bind ::
  Loc ->
  Loc ->
  RawBinder RT.RawType ->
  RT.RawTerm ->
  RT.RawTerm ->
  RT.RawTerm
bind startLoc endLoc (m, k, x, c1, c2, t) =
  bind' False startLoc endLoc (m, k, x, c1, c2, t)

bind' ::
  LetKind.MustIgnoreRelayedVars ->
  Loc ->
  Loc ->
  RawBinder RT.RawType ->
  RT.RawTerm ->
  RT.RawTerm ->
  RT.RawTerm
bind' mustIgnoreRelayedVars loc endLoc (m, _, x, c1, c2, t) e cont =
  m
    :< RT.Let
      (LetKind.Plain mustIgnoreRelayedVars)
      []
      (m, RP.Var VK.normal (Bare x), c1, c2, t)
      []
      []
      e
      []
      loc
      []
      cont
      endLoc

splitIntrospectiveClauses :: Hint -> T.Text -> [(RT.IntrospectClauseKey, C, a)] -> App (a, [a])
splitIntrospectiveClauses m value clauseList =
  case clauseList of
    [] ->
      raiseError m $ "This term does not support `" <> value <> "`."
    ((_, Just key), _, clause) : rest
      | key == value ->
          return (clause, map (\(_, _, dropped) -> dropped) rest)
      | otherwise -> do
          (selected, droppedRest) <- splitIntrospectiveClauses m value rest
          return (selected, clause : droppedRest)
    ((_, Nothing), _, clause) : rest ->
      return (clause, map (\(_, _, dropped) -> dropped) rest)

ensureIntrospectiveClauseSanity :: S.Set T.Text -> S.Set T.Text -> [(RT.IntrospectClauseKey, C, a)] -> App ()
ensureIntrospectiveClauseSanity valueSet foundSet clauseList =
  case clauseList of
    [] ->
      return ()
    ((mKey, mValue), _, _) : rest -> do
      let value = fromMaybe "default" mValue
      when (isJust mValue && not (S.member value valueSet)) $ do
        raiseError mKey $ "No such introspective value is defined: " <> value
      when (S.member value foundSet) $ do
        raiseError mKey $ "Found a duplicate introspective value: " <> value
      ensureIntrospectiveClauseSanity valueSet (S.insert value foundSet) rest

markDroppedClause :: (a -> App b) -> a -> App ()
markDroppedClause interpret clause =
  catchError (void $ interpret clause) (const $ return ())

getIntrospectiveValue :: H.Handle -> Hint -> T.Text -> App (T.Text, S.Set T.Text)
getIntrospectiveValue h m key = do
  let platform = Platform.getTargetPlatform (H.platformHandle h)
  case key of
    "target-arch" ->
      return (Arch.reify (P.getArch platform), S.fromList $ map Arch.reify [minBound .. maxBound])
    "target-os" ->
      return (OS.reify (P.getOS platform), S.fromList $ map OS.reify [minBound .. maxBound])
    "target-platform" ->
      return (P.reifyName platform, S.fromList $ map P.reifyName [minBound .. maxBound])
    _ ->
      raiseError m $ "No such introspective key is defined: " <> key

desugarIf :: H.Handle -> Hint -> RT.RawTerm -> RT.RawTerm -> RT.RawTerm -> App RT.RawTerm
desugarIf h m cond thenBody elseBody = do
  let m' = blur m
  boolType <- liftEither $ locatorToTypeVar m coreBool
  boolTrue <- liftEither $ locatorToName m' coreBoolTrue
  boolFalse <- liftEither $ locatorToName m' coreBoolFalse
  condVar <- liftIO $ Gensym.newTextFromText (H.gensymHandle h) "cond"
  let branches =
        SE.fromList
          SE.Brace
          SE.Bar
          [ (SE.fromList'' [(m', RP.Var VK.normal boolTrue)], [], thenBody),
            (SE.fromList'' [(m', RP.Var VK.normal boolFalse)], [], elseBody)
          ]
  let match = m :< RT.DataElim [] False (SE.fromList'' [m' :< RT.Var (Bare condVar)]) branches
  return $ bind fakeLoc fakeLoc (m', VK.normal, condVar, [], [], boolType) cond match

getElseBranch :: Hint -> [RT.KeywordClause RT.RawTerm] -> RT.RawTerm -> RT.RawTerm
getElseBranch m elseIfClauseList elseBody =
  case elseIfClauseList of
    [] ->
      elseBody
    elseIfClause : rest ->
      m :< RT.If elseIfClause rest ([], (elseBody, []))

doNotCare :: Hint -> WT.WeakType
doNotCare m =
  m :< WT.Tau

discernVar :: H.Handle -> Hint -> Name -> App WT.WeakTerm
discernVar h m name =
  case name of
    Bare s ->
      case parseNumericLiteral s of
        ParsedNumericLiteral (IntegerLiteral x) -> do
          hole <- liftIO $ WT.createTypeHole (H.gensymHandle h) m []
          return $ m :< WT.Prim (WPV.Int hole x)
        ParsedNumericLiteral (FloatingLiteral x) -> do
          hole <- liftIO $ WT.createTypeHole (H.gensymHandle h) m []
          return $ m :< WT.Prim (WPV.Float hole x)
        InvalidNumericLiteral numericClass ->
          raiseInvalidNumericLiteral m numericClass s
        NotNumeric ->
          case Map.lookup s (H.nameEnv h) of
            Just (mDef, name', layer, stage) -> do
              ensureCurrentLayerAndStage m h layer stage
              liftIO $ Unused.deleteVariable (H.unusedHandle h) name'
              liftIO $ Tag.insertLocalVar (H.tagHandle h) m (H.getSymbolOwner h name') mDef
              return $ m :< WT.Var name'
            Nothing ->
              discernGlobalVar h m name
    _ ->
      discernGlobalVar h m name

discernGlobalVar :: H.Handle -> Hint -> Name -> App WT.WeakTerm
discernGlobalVar h m name = do
  (dd, (_, gn)) <- resolveName h m name
  interpretGlobalName h m dd gn

ensureNotHeadOnly :: H.Handle -> Hint -> WT.WeakTerm -> App ()
ensureNotHeadOnly h m e =
  case e of
    _ :< WT.Var x ->
      forM_ (H.lookupHeadOnlyVar h x) $ raiseMissingArguments m (Ident.toText x)
    _ :< WT.VarGlobal _ dd ->
      ensureGlobalNotHeadOnly h m dd
    _ ->
      return ()

discernBareName :: H.Handle -> Hint -> RT.RawTerm -> App WT.WeakTerm
discernBareName h m term = do
  e <- discernHead h term
  ensureNotHeadOnly h m e
  return e

discernHead :: H.Handle -> RT.RawTerm -> App WT.WeakTerm
discernHead h term =
  case term of
    m :< RT.Var name ->
      discernVar h m name
    m :< RT.VarGlobal dd gn ->
      interpretGlobalName h m dd gn
    _ ->
      discern h term

ensureGlobalNotHeadOnly :: H.Handle -> Hint -> DD.DefiniteDescription -> App ()
ensureGlobalNotHeadOnly h m dd = do
  kindOrNone <- liftIO $ NameMap.lookupHeadOnlyKind (H.nameMapHandle h) dd
  forM_ kindOrNone $
    raiseMissingArguments m (renderDD (H.modulePathMap h) dd)

raiseMissingArguments :: Hint -> T.Text -> HOK.HeadOnlyKind -> App a
raiseMissingArguments m name kind =
  raiseError m $ "The " <> getHeadOnlyNoun kind <> " `" <> name <> "` must be applied to its arguments"

getHeadOnlyNoun :: HOK.HeadOnlyKind -> T.Text
getHeadOnlyNoun kind =
  case kind of
    HOK.Inline ->
      "inline function"
    HOK.Template ->
      "template"

discernPiElim ::
  H.Handle ->
  Hint ->
  IsDestinationCall ->
  RT.RawTerm ->
  Maybe (SE.Series RT.RawType) ->
  SE.Series (RT.MarkedArg RT.RawTerm) ->
  Maybe (SE.Series (Hint, Key, C, C, RT.RawTerm)) ->
  App WT.WeakTerm
discernPiElim h m isDestinationCall e mImpArgs expArgs mDefaultArgs = do
  e' <- discernHead h e
  (e'', impArgs') <- case mImpArgs of
    Nothing ->
      return (e', ImpArgs.Unspecified)
    Just impArgs -> do
      impArgs' <- mapM (discernType h) $ SE.extract impArgs
      passImpArgsToConstructor h e' impArgs'
  markedArgs <- forM (SE.extract expArgs) $ \(arg, isSourceArg) -> do
    arg' <- discern h arg
    return (arg', isSourceArg)
  let (expArgs', sourceArgs) = unzip markedArgs
  defaultArgs' <- case mDefaultArgs of
    Nothing ->
      return $ DefaultArgs.ByKey []
    Just defaultArgs -> do
      let (ks, vs) = unzip $ map (\(_, k, _, _, v) -> (k, v)) $ SE.extract defaultArgs
      ensureFieldLinearity m ks S.empty S.empty
      vs' <- mapM (discern h) vs
      return $ DefaultArgs.ByKey (zip ks vs')
  return $ m :< WT.PiElim (CCS.AsMarked isDestinationCall sourceArgs) e'' impArgs' expArgs' defaultArgs'

makeImplicitApplication :: Hint -> WT.WeakTerm -> [WT.WeakType] -> WT.WeakTerm
makeImplicitApplication m func impArgs =
  m :< WT.PiElim (CCS.AsMarked False []) func (ImpArgs.FullySpecified impArgs) [] (DefaultArgs.ByKey [])

passImpArgsToConstructor :: H.Handle -> WT.WeakTerm -> [WT.WeakType] -> App (WT.WeakTerm, ImpArgs.ImpArgs WT.WeakType)
passImpArgsToConstructor h func impArgs = do
  specifiedCons <- specifyConstructorImpArgs h func impArgs
  case specifiedCons of
    Just cons ->
      return (cons, ImpArgs.Unspecified)
    Nothing ->
      return (func, ImpArgs.FullySpecified impArgs)

specifyConstructorImpArgs :: H.Handle -> WT.WeakTerm -> [WT.WeakType] -> App (Maybe WT.WeakTerm)
specifyConstructorImpArgs h func impArgs =
  case func of
    m :< WT.PiElim spec cons@(mCons :< WT.VarGlobal _ dd) ImpArgs.Unspecified [] defaultArgs -> do
      gn <- resolveDefiniteDescription h mCons dd
      case gn of
        GN.DataIntro {} ->
          return $ Just $ m :< WT.PiElim spec cons (ImpArgs.FullySpecified impArgs) [] defaultArgs
        _ ->
          return Nothing
    _ ->
      return Nothing

discernPiElimByKeyPlain ::
  H.Handle ->
  Hint ->
  IsDestinationCall ->
  Name ->
  Maybe (SE.Series RT.RawType) ->
  SE.Series (RT.KeyValueArg RT.RawTerm) ->
  App WT.WeakTerm
discernPiElimByKeyPlain h m isDestinationCall name mImpArgs kvs = do
  let (ks, vs) = unzip $ map (\kv -> (RT.kvKey kv, RT.kvValue kv)) $ SE.extract kvs
  ensureFieldLinearity m ks S.empty S.empty
  (func', impArgs', (impKeys, expKeys, defaultKeys)) <- discernKeyCallee h m name mImpArgs
  when (any (`elem` impKeys) ks) $ do
    raiseError m "An implicit parameter cannot be specified by key"
  let keyMap = Map.fromList $ zip ks (repeat ())
  checkRedundancy m (expKeys ++ defaultKeys) keyMap
  forM_ (SE.extract kvs) $ \kv -> do
    let k = RT.kvKey kv
    when (k `elem` defaultKeys && snd (RT.kvValue kv)) $ do
      raiseError (RT.kvHint kv) $
        "The field `" <> k <> "` is a parameter with a default value, so it cannot be marked with `~`"
  vs' <- forM vs $ \(v, isSourceArg) -> do
    v' <- discern h v
    return (v', isSourceArg)
  let expKvs = Map.fromList $ zip ks vs'
  markedExpArgs <- resolveExpKeys h m expKeys expKvs
  let (expArgs, sourceArgs) = unzip markedExpArgs
  let defaultArgs = selectDefaultKeyArgs defaultKeys (Map.map fst expKvs)
  return $ m :< WT.PiElim (CCS.AsMarked isDestinationCall sourceArgs) func' impArgs' expArgs defaultArgs

discernKeyCallee ::
  H.Handle ->
  Hint ->
  Name ->
  Maybe (SE.Series RT.RawType) ->
  App (WT.WeakTerm, ImpArgs.ImpArgs WT.WeakType, ([ParamKey.ImpKey], [ExpKey], [DefaultKey]))
discernKeyCallee h m name mImpArgs =
  case name of
    Bare s
      | Just (_, x, _, _) <- Map.lookup s (H.nameEnv h) -> do
          RT.GeistKeys {geistImpKeys, geistExpKeys, geistDefaultKeys} <-
            case H.lookupLocalKeys h x of
              Just keys ->
                return keys
              Nothing ->
                raiseError m $ "The local variable `" <> s <> "` has no parameter names"
          func <- discernHead h $ m :< RT.Var name
          impArgs' <- case mImpArgs of
            Nothing ->
              return ImpArgs.Unspecified
            Just impArgs ->
              ImpArgs.FullySpecified <$> mapM (discernType h) (SE.extract impArgs)
          return (func, impArgs', (geistImpKeys, geistExpKeys, geistDefaultKeys))
    _ -> do
      (dd, (_, gn)) <- resolveName h m name
      func <- interpretGlobalName h m dd (GN.disableConstLikeFlag gn)
      keys <- ParamKey.lookupOrError (H.paramKeyHandle h) m dd
      case mImpArgs of
        Nothing ->
          return (func, ImpArgs.Unspecified, keys)
        Just impArgs -> do
          impArgs' <- mapM (discernType h) $ SE.extract impArgs
          (func', impArgs'') <- passImpArgsToConstructor h func impArgs'
          return (func', impArgs'', keys)

discernRecordUpdate ::
  H.Handle ->
  Hint ->
  Name ->
  Maybe (SE.Series RT.RawType) ->
  SE.Series (RT.KeyValueArg RT.RawTerm) ->
  (Hint, C, C, RT.RawTerm) ->
  App WT.WeakTerm
discernRecordUpdate h m name mImpArgs kvs (mRest, _, _, restValue) = do
  let m' = blur m
  ResolvedCons {consDD, consSourceFlags} <- resolveConstructor h m' name
  let specifiedKeys = map RT.kvKey $ SE.extract kvs
  (_, expKeys, _) <- ParamKey.lookupOrError (H.paramKeyHandle h) m' consDD
  let sourceFlagMap = Map.fromList $ zip expKeys consSourceFlags
  let sourceFlagOf key = Map.lookupDefault False key sourceFlagMap
  missingPairs <- forM (expKeys \\ specifiedKeys) $ \key -> do
    value <- liftIO $ Gensym.newTextFromText (H.gensymHandle h) key
    return (key, value)
  let mRest' = blur mRest
  restType <- liftIO $ RT.createTypeHole (H.gensymHandle h) mRest'
  let missingPatternItems =
        map (\(key, value) -> (key, (mRest', [], (RP.Var VK.normal (Bare value), sourceFlagOf key)))) missingPairs
  let prevValuePatternItems = mapMaybe (prevValuePatternItem sourceFlagOf) $ SE.extract kvs
  let restPatternItems = missingPatternItems ++ prevValuePatternItems
  let restPattern = RP.Cons name [] Nothing (RP.Of $ SE.fromList SE.Brace SE.Comma restPatternItems)
  let patParam = (mRest', restPattern, [], [], restType)
  let missingFields =
        map (\(key, value) -> plainKeyValueArg m' key (m' :< RT.Var (Bare value)) (sourceFlagOf key)) missingPairs
  let specifiedFields = map (\kv -> kv {RT.kvPrevValue = Nothing}) $ SE.extract kvs
  let bodyFields = SE.fromList SE.Brace SE.Comma $ specifiedFields ++ missingFields
  let body = m :< RT.PiElimByKey name [] mImpArgs False [] bodyFields Nothing
  discern h $ m' :< RT.Let (LetKind.Plain False) [] patParam [] [] restValue [] fakeLoc [] body fakeLoc

prevValuePatternItem ::
  (Key -> IsSourceArg) ->
  RT.KeyValueArg RT.RawTerm ->
  Maybe (Key, (Hint, C, RP.MarkedPattern))
prevValuePatternItem sourceFlagOf kv = do
  prevValue <- RT.kvPrevValue kv
  let key = RT.kvKey kv
  let pat = RP.Var (RT.prevValueKind prevValue) (Bare (RT.prevValueName prevValue))
  return (key, (RT.prevValueHint prevValue, [], (pat, sourceFlagOf key)))

plainKeyValueArg :: Hint -> Key -> RT.RawTerm -> IsSourceArg -> RT.KeyValueArg RT.RawTerm
plainKeyValueArg m key value isSourceArg =
  RT.KeyValueArg
    { RT.kvHint = m,
      RT.kvKey = key,
      RT.kvKeyComment = [],
      RT.kvValueComment = [],
      RT.kvPrevValue = Nothing,
      RT.kvValue = (value, isSourceArg)
    }

discernLambda :: H.Handle -> Hint -> RT.FuncInfo -> App WT.WeakTerm
discernLambda h m (RT.RawDef {geist, body, endLoc}) = do
  lamID <- liftIO $ Gensym.newCount (H.gensymHandle h)
  let (name, _) = RT.name geist
  let impParams = RT.extractParams $ RT.impParams geist
  let defaultParams = SE.extract $ fst $ RT.defaultParams geist
  let expParams = RT.extractParams $ RT.expParams geist
  (impParams', h') <- discernTypeBinder h impParams endLoc
  (expParams', h'') <- discernBinder h' expParams endLoc
  (defaultParams', h''') <- discernDefaultParams h'' defaultParams endLoc
  codType' <- discernType h''' $ snd $ RT.cod geist
  body' <- discern h''' body
  let isDestinationPassing = RT.isDestinationPassing geist
  let lam = m :< WT.PiIntro (AttrL.normal' name isDestinationPassing lamID codType') impParams' expParams' defaultParams' body'
  ensureLayerClosedness "function" m h lam
  return lam

discernLet ::
  H.Handle ->
  Hint ->
  LetKind ->
  (Hint, RP.RawPattern, C, C, RT.RawType) ->
  RT.RawTerm ->
  RT.RawTerm ->
  Loc ->
  Loc ->
  App WT.WeakTerm
discernLet h m letKind (mx, pat, c1, c2, t) e1@(m1 :< _) e2 startLoc endLoc = do
  let discernLet' isNoetic = do
        e1' <- discern h e1
        (k, x, e2') <- modifyLetContinuation h (mx, pat) isNoetic e2
        (mxt', e2'') <- discernBinderWithBody' h (mx, k, x, c1, c2, t) startLoc endLoc e2'
        liftIO $ Tag.insertBinder (H.tagHandle h) mxt'
        return $ m :< WT.Let mxt' e1' e2''
  case letKind of
    LetKind.Plain _ -> do
      discernLet' False
    LetKind.Noetic -> do
      discernLet' True
    LetKind.Bind -> do
      raiseError m "`bind` can only be used inside `with`"
    LetKind.Try -> do
      let m' = blur m
      eitherTypeInner <- liftEither $ locatorToTypeVar m' coreEither
      leftType <- liftIO $ RT.createTypeHole (H.gensymHandle h) m'
      let eitherType = m' :< RT.TyApp eitherTypeInner [] (SE.fromList' [leftType, t])
      e1' <- discern h e1
      tmpVar <- liftIO $ Gensym.newAnonymousText (H.gensymHandle h)
      eitherCont <- constructEitherBinder h m mx m1 pat tmpVar e2
      (mxt', eitherCont') <- discernBinderWithBody' h (mx, VK.normal, tmpVar, c1, c2, eitherType) startLoc endLoc eitherCont
      return $ m :< WT.Let mxt' e1' eitherCont'

constructEitherBinder ::
  H.Handle ->
  Hint ->
  Hint ->
  Hint ->
  RP.RawPattern ->
  RawIdent ->
  Cofree RT.RawTermF Hint ->
  App RT.RawTerm
constructEitherBinder h m mx m1 pat tmpVar cont = do
  let m' = blur m
  let mx' = blur mx
  let m1' = blur m1
  earlyRetVar <- liftIO $ Gensym.newAnonymousText (H.gensymHandle h)
  eitherL <- liftEither $ locatorToName m1 coreEitherLeft
  eitherR <- liftEither $ locatorToName m1 coreEitherRight
  eitherVarL <- liftEither $ locatorToVarGlobal m1 coreEitherLeft
  let longPattern = RP.Cons eitherR [] Nothing (RP.Paren (SE.fromList' [(mx, (pat, False))]))
  let earlyRetPattern = RP.Var VK.normal (Bare earlyRetVar)
  let shortPattern = RP.Cons eitherL [] Nothing (RP.Paren (SE.fromList' [(m', (earlyRetPattern, False))]))
  let longClause =
        ( SE.fromList'' [(mx', longPattern)],
          [],
          cont
        )
  let shortClause =
        ( SE.fromList'' [(m', shortPattern)],
          [],
          m' :< RT.piElim eitherVarL [m' :< RT.Var (Bare earlyRetVar)]
        )
  return $
    m'
      :< RT.DataElim
        []
        False
        (SE.fromList'' [m1' :< RT.Var (Bare tmpVar)])
        (SE.fromList SE.Brace SE.Bar [longClause, shortClause])

discernLetRec ::
  H.Handle ->
  Hint ->
  LDK.LocalDefKind ->
  RT.DefInfo ->
  Loc ->
  RT.RawTerm ->
  Loc ->
  App WT.WeakTerm
discernLetRec h m kind (RT.RawDef {geist, body, endLoc = bodyEndLoc}) startLoc cont endLoc = do
  ensureLocalDefStage m h kind
  let isDestinationPassing = RT.isDestinationPassing geist
  let impParams = RT.extractParams $ RT.impParams geist
  let defaultParams = SE.extract $ fst $ RT.defaultParams geist
  let expParams = RT.extractParams $ RT.expParams geist
  let mx = RT.hint geist
  let (x, _) = RT.name geist
  (impParams', h') <- discernTypeBinder h impParams bodyEndLoc
  (expParams', h'') <- discernBinder h' expParams bodyEndLoc
  (defaultParams', h''') <- discernDefaultParams h'' defaultParams bodyEndLoc
  codType' <- discernType h''' $ snd $ RT.cod geist
  self <- liftIO $ Gensym.newIdentFromText (H.gensymHandle h) x
  name <- liftIO $ Gensym.newIdentFromText (H.gensymHandle h) x
  let keys = RT.getGeistKeys geist
  hSelf <- markHeadOnly kind self <$> extendVarWithKeys h''' mx self keys
  liftIO $ Unused.deleteVariable (H.unusedHandle h) self
  liftIO $ SymLoc.insert (H.symLocHandle h) self (hintLocation mx) bodyEndLoc
  let hBody = H.withSymbolOwner hSelf self name
  body' <- discern hBody body
  lamID <- liftIO $ Gensym.newCount (H.gensymHandle h)
  let attr = AttrL.Attr {lamKind = LK.Fix kind isDestinationPassing (mx, VK.normal, self, codType'), identity = lamID}
  let fix = m :< WT.PiIntro attr impParams' expParams' defaultParams' body'
  ensureLayerClosedness "function" m h fix
  nameType <- liftIO (RT.createTypeHole (H.gensymHandle h) mx) >>= discernType h
  hCont <- markHeadOnly kind name <$> extendVarWithKeys h mx name keys
  cont' <- discern hCont cont
  liftIO $ SymLoc.insert (H.symLocHandle h) name startLoc endLoc
  let binder = (mx, VK.unmarkedCopy, name, nameType)
  liftIO $ Tag.insertBinder (H.tagHandle h) binder
  return $ m :< WT.Let binder fix cont'

markHeadOnly :: LDK.LocalDefKind -> Ident -> H.Handle -> H.Handle
markHeadOnly kind x h =
  maybe h (H.insertHeadOnlyVar h x) (LDK.getHeadOnlyKind kind)

discernIdent :: Hint -> H.Handle -> RawIdent -> App (Hint, (Hint, Ident))
discernIdent mUse h x =
  case Map.lookup x (H.nameEnv h) of
    Nothing ->
      raiseError mUse $ "Undefined variable: " <> x
    Just (mDef, x', layer, stage) -> do
      ensureCurrentLayerAndStage mUse h layer stage
      ensureNotHeadOnly h mUse $ mUse :< WT.Var x'
      liftIO $ Unused.deleteVariable (H.unusedHandle h) x'
      return (mDef, (mUse, x'))

ensureSourceMarkStage :: H.Handle -> [RawBinder a] -> App ()
ensureSourceMarkStage h binders =
  forM_ binders $ \(mx, k, _, _, _, _) ->
    when (VK.isSource k) $ ensureRuntimeStage mx h "`+`"

discernBinder ::
  H.Handle ->
  [RawBinder RT.RawType] ->
  Loc ->
  App ([BinderF WT.WeakType], H.Handle)
discernBinder h binder endLoc =
  case binder of
    [] -> do
      return ([], h)
    rawBinder@(mx, k, x, _, _, t) : xts -> do
      ensureSourceMarkStage h [rawBinder]
      t' <- discernType h t
      x' <- liftIO $ Gensym.newIdentFromText (H.gensymHandle h) x
      h' <- extendVar h mx x'
      (xts', h'') <- discernBinder h' xts endLoc
      liftIO $ Tag.insertBinder (H.tagHandle h'') (mx, k, x', t')
      liftIO $ SymLoc.insert (H.symLocHandle h'') x' (hintLocation mx) endLoc
      return ((mx, k, x', t') : xts', h'')

discernTypeBinder ::
  H.Handle ->
  [RawBinder RT.RawType] ->
  Loc ->
  App ([BinderF WT.WeakType], H.Handle)
discernTypeBinder h binder endLoc =
  case binder of
    [] -> do
      return ([], h)
    (mx, k, x, _, _, t) : xts -> do
      t' <- discernKind h t
      x' <- liftIO $ Gensym.newIdentFromText (H.gensymHandle h) x
      h' <- extendTypeVar h mx x'
      (xts', h'') <- discernTypeBinder h' xts endLoc
      liftIO $ Tag.insertBinder (H.tagHandle h'') (mx, k, x', t')
      liftIO $ SymLoc.insert (H.symLocHandle h'') x' (hintLocation mx) endLoc
      return ((mx, k, x', t') : xts', h'')

discernDefaultParams ::
  H.Handle ->
  [(RawBinder RT.RawType, RT.RawTerm)] ->
  Loc ->
  App ([(BinderF WT.WeakType, WT.WeakTerm)], H.Handle)
discernDefaultParams h binder endLoc =
  case binder of
    [] -> do
      return ([], h)
    ((mx, k, x, _, _, t), defaultValue) : xts -> do
      t' <- discernType h t
      defaultValue' <- discern h defaultValue
      x' <- liftIO $ Gensym.newIdentFromText (H.gensymHandle h) x
      h' <- extendVar h mx x'
      (xts', h'') <- discernDefaultParams h' xts endLoc
      liftIO $ Tag.insertBinder (H.tagHandle h'') (mx, k, x', t')
      liftIO $ SymLoc.insert (H.symLocHandle h'') x' (hintLocation mx) endLoc
      return (((mx, k, x', t'), defaultValue') : xts', h'')

discernTypeDefaultParams ::
  H.Handle ->
  [(RawBinder RT.RawType, RT.RawTerm)] ->
  Loc ->
  App ([(BinderF WT.WeakType, WT.WeakTerm)], H.Handle)
discernTypeDefaultParams h binder endLoc =
  case binder of
    [] -> do
      return ([], h)
    ((mx, k, x, _, _, t), defaultValue) : xts -> do
      t' <- discernKind h t
      defaultValue' <- discern h {H.nameEnv = emptyNameEnv} defaultValue
      x' <- liftIO $ Gensym.newIdentFromText (H.gensymHandle h) x
      h' <- extendTypeVar h mx x'
      (xts', h'') <- discernTypeDefaultParams h' xts endLoc
      liftIO $ Tag.insertBinder (H.tagHandle h'') (mx, k, x', t')
      liftIO $ SymLoc.insert (H.symLocHandle h'') x' (hintLocation mx) endLoc
      return (((mx, k, x', t'), defaultValue') : xts', h'')

discernKind :: H.Handle -> RT.RawType -> App WT.WeakType
discernKind h =
  discernType (h {H.typeNameEnv = emptyNameEnv})

discernBinder' ::
  H.Handle ->
  [RawBinder RT.RawType] ->
  App ([BinderF WT.WeakType], H.Handle)
discernBinder' h binder =
  case binder of
    [] -> do
      return ([], h)
    rawBinder@(mx, k, x, _, _, t) : xts -> do
      ensureSourceMarkStage h [rawBinder]
      t' <- discernType h t
      x' <- liftIO $ Gensym.newIdentFromText (H.gensymHandle h) x
      h' <- extendVar h mx x'
      (xts', h'') <- discernBinder' h' xts
      liftIO $ Tag.insertBinder (H.tagHandle h) (mx, k, x', t')
      return ((mx, k, x', t') : xts', h'')

discernTypeBinder' ::
  H.Handle ->
  [RawBinder RT.RawType] ->
  App ([BinderF WT.WeakType], H.Handle)
discernTypeBinder' h binder =
  case binder of
    [] -> do
      return ([], h)
    (mx, k, x, _, _, t) : xts -> do
      t' <- discernKind h t
      x' <- liftIO $ Gensym.newIdentFromText (H.gensymHandle h) x
      h' <- extendTypeVar h mx x'
      (xts', h'') <- discernTypeBinder' h' xts
      liftIO $ Tag.insertBinder (H.tagHandle h) (mx, k, x', t')
      return ((mx, k, x', t') : xts', h'')

discernBinderWithBody' ::
  H.Handle ->
  RawBinder RT.RawType ->
  Loc ->
  Loc ->
  RT.RawTerm ->
  App (BinderF WT.WeakType, WT.WeakTerm)
discernBinderWithBody' h (mx, k, x, _, _, codType) startLoc endLoc e = do
  codType' <- discernType h codType
  x' <- liftIO $ Gensym.newIdentFromText (H.gensymHandle h) x
  h'' <- extendVar h mx x'
  e' <- discern h'' e
  liftIO $ SymLoc.insert (H.symLocHandle h'') x' startLoc endLoc
  return ((mx, k, x', codType'), e')

discernPatternMatrix ::
  H.Handle ->
  [RP.RawPatternRow RT.RawTerm] ->
  App (PAT.PatternMatrix ([Ident], [(BinderF WT.WeakType, WT.WeakTerm)], WT.WeakTerm))
discernPatternMatrix h patternMatrix =
  case List.uncons patternMatrix of
    Nothing ->
      return $ PAT.new []
    Just (row, rows) -> do
      row' <- discernPatternRow h row
      rows' <- discernPatternMatrix h rows
      return $ PAT.consRow row' rows'

discernPatternRow ::
  H.Handle ->
  RP.RawPatternRow RT.RawTerm ->
  App (PAT.PatternRow ([Ident], [(BinderF WT.WeakType, WT.WeakTerm)], WT.WeakTerm))
discernPatternRow h (patList, _, body) = do
  (patList', body') <- discernPatternRow' h (SE.extract patList) [] [] body
  return (V.fromList patList', body')

discernPatternRow' ::
  H.Handle ->
  [(Hint, RP.RawPattern)] ->
  NameBindings ->
  NameBindings ->
  RT.RawTerm ->
  App ([(Hint, PAT.Pattern)], ([Ident], [(BinderF WT.WeakType, WT.WeakTerm)], WT.WeakTerm))
discernPatternRow' h patList newVarList newTypeVarList body = do
  case patList of
    [] -> do
      ensureVariableLinearity newVarList
      ensureVariableLinearity newTypeVarList
      h' <- liftIO $ H.extendByNameBindings h VDK.Normal newVarList
      h'' <- liftIO $ H.extendTypeByNameBindings h' VDK.Normal newTypeVarList
      body' <- discern h'' body
      return ([], ([], [], body'))
    pat : rest -> do
      (pat', varsInPat, typeVarsInPat) <- discernPattern h (H.currentLayer h) (H.currentStage h) pat
      (rest', body') <- discernPatternRow' h rest (varsInPat ++ newVarList) (typeVarsInPat ++ newTypeVarList) body
      return (pat' : rest', body')

ensureVariableLinearity :: NameBindings -> App ()
ensureVariableLinearity vars = do
  let linearityErrors = getNonLinearOccurrences vars S.empty []
  unless (null linearityErrors) $ throwError $ E.MakeError linearityErrors

getNonLinearOccurrences :: NameBindings -> S.Set T.Text -> [(Hint, T.Text)] -> [L.Log]
getNonLinearOccurrences vars found nonLinear =
  case vars of
    [] -> do
      let nonLinearVars = reverse $ ListUtils.nubOrdOn snd nonLinear
      flip map nonLinearVars $ \(m, x) ->
        L.newLog m L.Error $
          "the pattern variable `"
            <> x
            <> "` is used non-linearly"
    (from, (m, _, _, _)) : rest
      | S.member from found ->
          getNonLinearOccurrences rest found ((m, from) : nonLinear)
      | otherwise ->
          getNonLinearOccurrences rest (S.insert from found) nonLinear

discernPattern ::
  H.Handle ->
  Layer ->
  Stage ->
  (Hint, RP.RawPattern) ->
  App ((Hint, PAT.Pattern), NameBindings, NameBindings)
discernPattern h layer stage (m, pat) = do
  case pat of
    RP.Var k name -> do
      case name of
        Bare x ->
          case parseNumericLiteral x of
            ParsedNumericLiteral (IntegerLiteral i) -> do
              when (VK.isMarkedCopy k) $
                raiseError m "Numeric literal cannot be marked with `!`"
              return ((m, PAT.Literal (LI.Int i)), [], [])
            ParsedNumericLiteral (FloatingLiteral _) ->
              raiseError m $ "A floating-point literal cannot be used as a pattern: `" <> x <> "`"
            InvalidNumericLiteral numericClass ->
              raiseInvalidNumericLiteral m numericClass x
            _
              | isConsName x && k == VK.normal -> do
                  resolvedCons <- resolveConstructor h m $ Bare x
                  discernConstantPattern h layer stage m name resolvedCons Nothing
              | otherwise -> do
                  x' <- liftIO $ Gensym.newIdentFromText (H.gensymHandle h) x
                  return ((m, PAT.Var k x'), [(x, (m, x', layer, stage))], [])
        _ -> do
          when (VK.isMarkedCopy k) $
            raiseError m "Locator patterns cannot be marked with `!`"
          (dd, (_, gn)) <- resolveName h m name
          case resolveConstructorMaybe dd gn of
            Just resolvedCons ->
              discernConstantPattern h layer stage m name resolvedCons Nothing
            Nothing -> do
              let dd' = renderDD (H.modulePathMap h) dd
              raiseError m $
                "The symbol `" <> dd' <> "` is not defined as a constuctor"
    RP.Cons cons _ mImpBinders mArgs -> do
      resolvedCons@ResolvedCons {..} <- resolveConstructor h m cons
      let discernMarkedArgs = mapM (discernPattern h layer stage . stripPatternMark)
      case mArgs of
        RP.Omitted ->
          discernConstantPattern h layer stage m cons resolvedCons mImpBinders
        RP.Paren markedArgs -> do
          ensureNonConstantConstructor m cons isConstLike
          (impBinders, typeVars) <- discernPatternImpBinders h layer stage m cons resolvedCons mImpBinders
          let markedArgs' = SE.extract markedArgs
          ensurePatternMarkAgreement consSourceFlags markedArgs'
          (args, varsList, typeVarsList) <- unzip3 <$> discernMarkedArgs markedArgs'
          return ((m, PAT.Cons (PAT.ConsInfo {..})), concat varsList, typeVars ++ concat typeVarsList)
        RP.Of mkvs -> do
          ensureNonConstantConstructor m cons isConstLike
          (impBinders, typeVars) <- discernPatternImpBinders h layer stage m cons resolvedCons mImpBinders
          let (ks, mvcs) = unzip $ SE.extract mkvs
          let mvs = map (\(mv, _, v) -> (mv, v)) mvcs
          ensureFieldLinearity m ks S.empty S.empty
          (_, expKeys, _) <- ParamKey.lookupOrError (H.paramKeyHandle h) m consDD
          defaultKeyMap <- liftIO $ constructDefaultKeyMap h m $ zip expKeys consSourceFlags
          let specifiedKeyMap = Map.fromList $ zip ks mvs
          let kvs' = Map.union specifiedKeyMap defaultKeyMap
          markedArgs <- resolveExpKeys h m expKeys kvs'
          checkRedundancy m expKeys kvs'
          ensurePatternMarkAgreement consSourceFlags markedArgs
          (args, varsList, typeVarsList) <- unzip3 <$> discernMarkedArgs markedArgs
          return ((m, PAT.Cons (PAT.ConsInfo {..})), concat varsList, typeVars ++ concat typeVarsList)
    RP.RuneIntro r -> do
      return ((m, PAT.Literal (LI.Rune r)), [], [])

discernConstantPattern ::
  H.Handle ->
  Layer ->
  Stage ->
  Hint ->
  Name ->
  ResolvedCons ->
  Maybe RP.ImpBinders ->
  App ((Hint, PAT.Pattern), NameBindings, NameBindings)
discernConstantPattern h layer stage m cons resolvedCons@ResolvedCons {..} mImpBinders = do
  unless isConstLike $ do
    let consDD' = renderDD (H.modulePathMap h) consDD
    raiseError m $
      "The constructor `" <> consDD' <> "` cannot be used as a constant"
  (impBinders, typeVars) <- discernPatternImpBinders h layer stage m cons resolvedCons mImpBinders
  return ((m, PAT.Cons (PAT.ConsInfo {args = [], ..})), [], typeVars)

ensureNonConstantConstructor :: Hint -> Name -> IsConstLike -> App ()
ensureNonConstantConstructor m cons isConstLike =
  when isConstLike $
    raiseError m $
      "The constructor `" <> showName cons <> "` cannot have any arguments"

discernPatternImpBinders ::
  H.Handle ->
  Layer ->
  Stage ->
  Hint ->
  Name ->
  ResolvedCons ->
  Maybe RP.ImpBinders ->
  App ([Maybe (Hint, Ident)], NameBindings)
discernPatternImpBinders h layer stage m cons ResolvedCons {dataArity, consImpParamNames} mImpBinders = do
  let typeParamNum = Arity.reify dataArity + length consImpParamNames
  case mImpBinders of
    Nothing ->
      return (replicate typeParamNum Nothing, [])
    Just impBinders -> do
      let typeParams' = SE.extract impBinders
      when (length typeParams' /= typeParamNum) $ do
        raiseError m $
          "The constructor `"
            <> showName cons
            <> "` expects "
            <> T.pack (show typeParamNum)
            <> " implicit arguments, but found "
            <> T.pack (show (length typeParams'))
            <> "."
      bindings <- forM typeParams' $ \(mx, x) -> do
        if isAnonymousName x
          then return (Nothing, [])
          else do
            x' <- liftIO $ Gensym.newIdentFromText (H.gensymHandle h) x
            return (Just (mx, x'), [(x, (mx, x', layer, stage))])
      let (typeParams'', typeVarsList) = unzip bindings
      return (typeParams'', concat typeVarsList)

constructDefaultKeyMap :: H.Handle -> Hint -> [(Key, IsSourceArg)] -> IO (Map.HashMap Key (Hint, RP.MarkedPattern))
constructDefaultKeyMap h m keyList = do
  names <- mapM (const $ Gensym.newAnonymousText (H.gensymHandle h)) keyList
  let entries = zipWith (\(k, isSourceArg) v -> (k, (m, (RP.Var VK.normal (Bare v), isSourceArg)))) keyList names
  return $ Map.fromList entries

stripPatternMark :: (Hint, RP.MarkedPattern) -> (Hint, RP.RawPattern)
stripPatternMark (m, (pat, _)) =
  (m, pat)

ensurePatternMarkAgreement :: [IsSourceArg] -> [(Hint, RP.MarkedPattern)] -> App ()
ensurePatternMarkAgreement sourceFlags markedArgs =
  forM_ (zip sourceFlags markedArgs) $ \(isSourceField, (mArg, (_, isSourceArg))) -> do
    case (isSourceField, isSourceArg) of
      (True, False) ->
        raiseError mArg "This field is stored inline, so this pattern must be marked with `+`"
      (False, True) ->
        raiseError mArg "This field is not stored inline, so this pattern must not be marked with `+`"
      _ ->
        return ()

ensureStringLiteralTypes :: H.Handle -> Hint -> App ()
ensureStringLiteralTypes h m = do
  stringName <- liftEither $ locatorToName m coreString
  binaryName <- liftEither $ locatorToName m coreBinary
  void $ resolveName h (blur m) stringName
  void $ resolveName h (blur m) binaryName

ensureCodeVariableType :: H.Handle -> Hint -> App ()
ensureCodeVariableType h m = do
  codeVariableName <- liftEither $ locatorToName m coreCodeVariable
  void $ resolveName h (blur m) codeVariableName

locatorToName :: Hint -> T.Text -> Either E.Error Name
locatorToName m text = do
  Locator <$> L.reflect m text

locatorToVarGlobal :: Hint -> T.Text -> Either E.Error RT.RawTerm
locatorToVarGlobal m text = do
  l <- L.reflect (blur m) text
  return $ blur m :< RT.Var (Locator l)

locatorToTypeVar :: Hint -> T.Text -> Either E.Error RT.RawType
locatorToTypeVar m text = do
  l <- L.reflect (blur m) text
  return $ blur m :< RT.TyVar (Locator l)

getLayer :: Hint -> H.Handle -> Ident -> App Layer
getLayer m h x =
  case Map.lookup (Ident.toText x) (H.nameEnv h) of
    Nothing ->
      raiseCritical m $ "Kernel.Parse.Internal.Discern.getLayer: Undefined variable: " <> Ident.toText x
    Just (_, _, l, _) -> do
      return l

findExternalVariable :: Hint -> H.Handle -> WT.WeakTerm -> App (Maybe (Ident, Layer))
findExternalVariable m h e = do
  let fvs = S.toList $ freeVars e
  ls <- mapM (getLayer m h) fvs
  return $ List.find (\(_, l) -> l > H.currentLayer h) $ zip fvs ls

ensureLayerClosedness :: T.Text -> Hint -> H.Handle -> WT.WeakTerm -> App ()
ensureLayerClosedness subject mClosure h e = do
  mvar <- findExternalVariable mClosure h e
  case mvar of
    Nothing ->
      return ()
    Just (x, l) -> do
      raiseError mClosure $
        "This "
          <> subject
          <> " is at the layer "
          <> T.pack (show (H.currentLayer h))
          <> ", but the free variable `"
          <> Ident.toText x
          <> "` is at the layer "
          <> T.pack (show l)
          <> " (> "
          <> T.pack (show (H.currentLayer h))
          <> ")"

ensureCurrentLayerAndStage :: Hint -> H.Handle -> Layer -> Stage -> App ()
ensureCurrentLayerAndStage m h layer stage = do
  when (layer /= H.currentLayer h) $ do
    raiseLayerError m (H.currentLayer h) layer
  when (stage /= H.currentStage h) $ do
    raiseStageError m (H.currentStage h) stage

raiseLayerError :: Hint -> Layer -> Layer -> App a
raiseLayerError m expected found = do
  raiseError m $
    "Expected layer:\n  "
      <> T.pack (show expected)
      <> "\nFound layer:\n  "
      <> T.pack (show found)

raiseStageError :: Hint -> Stage -> Stage -> App a
raiseStageError m expected found = do
  raiseError m $
    "Expected stage:\n  "
      <> T.pack (show expected)
      <> "\nFound stage:\n  "
      <> T.pack (show found)

ensureRuntimeStage :: Hint -> H.Handle -> T.Text -> App ()
ensureRuntimeStage m h target = do
  let stage = H.currentStage h
  when (stage >= 1) $ do
    raiseError m $
      target
        <> " is only allowed at stage <= 0, but found stage "
        <> T.pack (show stage)

ensureCompileStage :: Hint -> H.Handle -> T.Text -> App ()
ensureCompileStage m h target = do
  let stage = H.currentStage h
  when (stage <= 0) $ do
    raiseError m $
      target
        <> " is only allowed at stage >= 1, but found stage "
        <> T.pack (show stage)

isCompileStage :: H.Handle -> Bool
isCompileStage h =
  H.currentStage h >= 1

ensureLocalDefStage :: Hint -> H.Handle -> LDK.LocalDefKind -> App ()
ensureLocalDefStage m h kind =
  if LDK.isMeta kind
    then ensureCompileStage m h $ "`" <> LDK.toText kind <> "`"
    else ensureRuntimeStage m h $ "`" <> LDK.toText kind <> "`"

asOpaqueValue :: RT.RawTerm -> RT.RawTerm
asOpaqueValue e@(m :< _) =
  m :< RT.Magic [] (RT.OpaqueValue [] ([], (e, [])))

ensureNoDuplicateForeignName :: H.Handle -> S.Set EN.ExternalName -> [RawForeignItemF a] -> App ()
ensureNoDuplicateForeignName h foundNameSet itemList =
  case itemList of
    [] ->
      return ()
    RawForeignItemF m name _ _ : rest -> do
      mDef <- liftIO $ PreDecl.lookup (H.preDeclHandle h) name
      when (isJust mDef || S.member name foundNameSet) $ do
        raiseError m $ "`" <> EN.reify name <> "` is already declared"
      mExposed <- liftIO $ PreDecl.lookupExposed (H.preDeclHandle h) name
      when (isJust mExposed) $ do
        raiseError m $ "`" <> EN.reify name <> "` is already exposed"
      ensureNoDuplicateForeignName h (S.insert name foundNameSet) rest

interpretForeign :: H.Handle -> [RawForeignItemF WT.WeakType] -> IO [WT.WeakForeign]
interpretForeign h foreignItemList = do
  mapM (interpretForeignItem h) foreignItemList

interpretForeignItem :: H.Handle -> RawForeignItemF WT.WeakType -> IO WT.WeakForeign
interpretForeignItem h (RawForeignItemF m name _ sig) = do
  Tag.insertExternalName (H.tagHandle h) m name m
  PreDecl.insert (H.preDeclHandle h) name m
  Unused.insertForeign (H.unusedHandle h) name m
  return $ F.Foreign m name (interpretForeignSignature sig)

interpretForeignSignature :: RawForeignSignatureF WT.WeakType -> F.ForeignSignature WT.WeakType
interpretForeignSignature sig =
  case sig of
    RawForeignFunction domList _ _ cod ->
      F.Function (SE.extract domList) cod
    RawForeignVariable _ t ->
      F.Variable t

selectDefaultKeyArgs :: [DefaultKey] -> Map.HashMap Key a -> DefaultArgs.DefaultArgs a
selectDefaultKeyArgs defaultKeys kvs = do
  let args = mapMaybe (\k -> fmap (k,) (Map.lookup k kvs)) defaultKeys
  DefaultArgs.ByKey args

resolveExpKeys :: H.Handle -> Hint -> [ExpKey] -> Map.HashMap Key a -> App [a]
resolveExpKeys h m expKeys kvs = do
  case expKeys of
    [] ->
      return []
    expKey : rest -> do
      case Map.lookup expKey kvs of
        Just value -> do
          args <- resolveExpKeys h m rest kvs
          return $ value : args
        Nothing -> do
          raiseError m $ "The field `" <> expKey <> "` is missing"

checkRedundancy :: Hint -> [Key] -> Map.HashMap Key a -> App ()
checkRedundancy m allowedKeys kvs = do
  let keys = Map.keys kvs
  let diff = keys \\ allowedKeys
  if null diff
    then return ()
    else raiseError m $ "The following field(s) are redundant:\n" <> showKeyList diff

buildFoldRight :: RT.RawTerm -> [RT.RawTerm] -> App RT.RawTerm
buildFoldRight func@(mFunc :< _) argList =
  case argList of
    [] -> do
      raiseCritical mFunc "`buildFoldRight` requires at least one argument"
    [lastArg] ->
      return lastArg
    (firstArg : restArgs) -> do
      restTerm <- buildFoldRight func restArgs
      return $ mFunc :< RT.piElim func [firstArg, restTerm]

buildFoldLeft :: RT.RawTerm -> [RT.RawTerm] -> App RT.RawTerm
buildFoldLeft func@(mFunc :< _) argList =
  case argList of
    [] -> do
      raiseCritical mFunc "`buildFoldLeft` requires at least one argument"
    [firstArg] ->
      return firstArg
    (firstArg : secondArg : restArgs) -> do
      let headTerm = mFunc :< RT.piElim func [firstArg, secondArg]
      buildFoldLeft func $ headTerm : restArgs

ensureLocalVar :: Hint -> T.Text -> App ()
ensureLocalVar m s = do
  when (isConsName s) $ do
    raiseError m "Local variables cannot be capitalized"

extendVar :: H.Handle -> Hint -> Ident -> App H.Handle
extendVar h m newVar = do
  ensureLocalVar m (Ident.toText newVar)
  liftIO $ H.extend' h m newVar VDK.Normal

extendVarWithKeys :: H.Handle -> Hint -> Ident -> RT.GeistKeys -> App H.Handle
extendVarWithKeys h m newVar keys = do
  h' <- extendVar h m newVar
  return $ H.insertLocalKeys h' newVar keys

extendTypeVar :: H.Handle -> Hint -> Ident -> App H.Handle
extendTypeVar h m newVar = do
  ensureLocalVar m (Ident.toText newVar)
  liftIO $ H.extendType' h m newVar VDK.Normal
