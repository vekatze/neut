module Kernel.Elaborate.Elaborate
  ( getWeakTypeEnv,
    elaborate,
    elaborateType,
  )
where

import App.App (App)
import App.Error qualified as E
import App.Run (raiseCritical, raiseError)
import Console.ReportMode qualified as Report
import Control.Comonad.Cofree
import Control.Monad
import Control.Monad.Except (MonadError (catchError, throwError))
import Control.Monad.IO.Class
import Data.Bifunctor
import Data.Bitraversable (bimapM)
import Data.ByteString qualified as BS
import Data.Containers.ListUtils (nubOrdOn)
import Data.Foldable (toList)
import Data.IORef
import Data.IntMap qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Maybe (fromMaybe)
import Data.Set qualified as S
import Data.Text qualified as T
import Gensym.Trick qualified as Gensym
import Kernel.Common.Arch qualified as Arch
import Kernel.Common.Cache qualified as Cache
import Kernel.Common.Const (holeLiteral)
import Kernel.Common.CreateGlobalHandle qualified as Global
import Kernel.Common.Handle.Global.Data qualified as Data
import Kernel.Common.Handle.Global.Def qualified as Definition
import Kernel.Common.Handle.Global.GlobalRemark qualified as GlobalRemark
import Kernel.Common.Handle.Global.ModulePath qualified as ModulePath
import Kernel.Common.Handle.Global.OptimizableData qualified as OptimizableData
import Kernel.Common.Handle.Global.ParamKey qualified as ParamKey
import Kernel.Common.Handle.Global.Platform qualified as Platform
import Kernel.Common.Handle.Global.Resource qualified as Resource
import Kernel.Common.Handle.Global.Type qualified as Type
import Kernel.Common.Handle.Global.TypeDef qualified as TypeDef
import Kernel.Common.Handle.Global.WeakTypeDef qualified as WeakTypeDef
import Kernel.Common.Handle.Local.BranchAgreement qualified as BranchAgreement
import Kernel.Common.Handle.Local.Tag qualified as Tag
import Kernel.Common.ManageCache qualified as Cache
import Kernel.Common.Module qualified as Module
import Kernel.Common.OptimizableData qualified as OD
import Kernel.Common.Source qualified as Source
import Kernel.Common.StorageWidth qualified as StorageWidth
import Kernel.Common.Target hiding (Main)
import Kernel.Common.TopLevelReferences (TopLevelReferences)
import Kernel.Common.Trace qualified as Trace
import Kernel.Elaborate.Handle
import Kernel.Elaborate.Internal.EnsureAffinity qualified as EnsureAffinity
import Kernel.Elaborate.Internal.EnsureEmbeddable (ensureEmbeddable)
import Kernel.Elaborate.Internal.Handle.Constraint qualified as Constraint
import Kernel.Elaborate.Internal.Handle.Hole qualified as Hole
import Kernel.Elaborate.Internal.Handle.LocalLogs qualified as LocalLogs
import Kernel.Elaborate.Internal.Handle.WeakType qualified as WeakType
import Kernel.Elaborate.Internal.Infer qualified as Infer
import Kernel.Elaborate.Internal.Registration
import Kernel.Elaborate.Internal.TypeMessage (showTypeInMessage)
import Kernel.Elaborate.Internal.TypeUtil (inlineType)
import Kernel.Elaborate.Internal.TypeUtil qualified as TypeUtil
import Kernel.Elaborate.Internal.Unify qualified as Unify
import Kernel.Elaborate.PublicSignature qualified as PublicSignature
import Kernel.Elaborate.TypeHoleSubst qualified as THS
import Language.Common.Annotation qualified as AN
import Language.Common.Attr.Lam qualified as AttrL
import Language.Common.AttrSpec qualified as AS
import Language.Common.BaseLowType qualified as BLT
import Language.Common.BaseName qualified as BN
import Language.Common.BasePrimType qualified as BPT
import Language.Common.Binder
import Language.Common.CallConv qualified as CC
import Language.Common.CallConvSpec qualified as CCS
import Language.Common.CellLayout qualified as CL
import Language.Common.CreateSymbol qualified as Gensym
import Language.Common.DataInfo qualified as DI
import Language.Common.DataSize qualified as DS
import Language.Common.DecisionTree qualified as DT
import Language.Common.DefaultArgs qualified as DefaultArgs
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.ExactFloat (ExactFloat (..), roundExactFloat, showExactFloat)
import Language.Common.ExternalName qualified as EN
import Language.Common.Foreign qualified as F
import Language.Common.ForeignCodType qualified as FCT
import Language.Common.Geist qualified as G
import Language.Common.HoleID qualified as HID
import Language.Common.Ident
import Language.Common.Ident.Reify qualified as Ident
import Language.Common.IsConstLike (IsConstLike)
import Language.Common.IsDestinationPassing (IsDestinationPassing)
import Language.Common.LamKind qualified as LK
import Language.Common.Literal qualified as LI
import Language.Common.LowMagic qualified as LM
import Language.Common.Magic qualified as M
import Language.Common.ModuleID qualified as MID
import Language.Common.NominalTag (isExpandedTag)
import Language.Common.PiKind qualified as PK
import Language.Common.PrimNumSize
import Language.Common.PrimNumSize.Wrap qualified as Wrap
import Language.Common.PrimType qualified as PT
import Language.Common.PrimType.FromBasePrimType (fromBasePrimType)
import Language.Common.PrimType.ToText qualified as PrimType
import Language.Common.SourceLocator qualified as SL
import Language.Common.StmtKind qualified as SK
import Language.Common.StrictGlobalLocator qualified as SGL
import Language.Common.Text.Util (decodeUtf8Bytes)
import Language.Common.VarKind qualified as VK
import Language.LowComp.DeclarationName qualified as DN
import Language.Term.DataInfo qualified as DataInfo
import Language.Term.PrimValue qualified as PV
import Language.Term.Stmt
import Language.Term.Term qualified as TM
import Language.Term.Trace qualified as TermTrace
import Language.Term.TraceID (noTrace)
import Language.Term.TraceSites qualified as TraceSites
import Language.Term.Weaken
import Language.WeakTerm.Subst qualified as Subst
import Language.WeakTerm.ToText
import Language.WeakTerm.ToText qualified as Weak
import Language.WeakTerm.WeakPrimValue qualified as WPV
import Language.WeakTerm.WeakStmt
import Language.WeakTerm.WeakTerm qualified as WT
import Logger.Debug qualified as Logger
import Logger.Hint
import Logger.Log qualified as L
import Logger.LogLevel qualified as LL

elaborate :: Handle -> Target -> [L.Log] -> Either Cache.DefinitionCache ([WeakStmt], TopLevelReferences) -> App [Stmt]
elaborate h t logs cacheOrStmt = do
  case cacheOrStmt of
    Left cache -> do
      let stmtList = Cache.stmtList cache ++ Cache.instanceStmtList cache
      let traceSiteIDsList = maybe (repeat Nothing) (map Just) $ Cache.knownTraceSiteIDs cache
      register h $ mconcat $ zipWith makeRegistration traceSiteIDsList stmtList
      insertRemarks h logs
      liftIO $ Gensym.setCount (gensymHandle h) $ Cache.countSnapshot cache
      return stmtList
    Right (stmtList, topLevelReferences) -> do
      let action = analyzeStmtList h stmtList >>= synthesizeStmtList h t logs topLevelReferences
      catchError action $ \e -> do
        saveLocationTree h t
        throwError e

insertRemarks :: Handle -> [L.Log] -> App ()
insertRemarks h logs =
  when (Module.moduleID (Source.sourceModule (currentSource h)) == MID.Main) $
    liftIO $
      GlobalRemark.insert (globalRemarkHandle h) logs

saveLocationTree :: Handle -> Target -> App ()
saveLocationTree h t = do
  tmap <- liftIO $ Tag.get (tagHandle h)
  Cache.saveLocationCache (pathHandle h) t (currentSource h) (cacheTimeStamp h) $ Cache.LocationCache tmap

analyzeStmtList :: Handle -> [WeakStmt] -> App [WeakStmt]
analyzeStmtList h stmtList = do
  requireBranchAgreement h
  let nominalNames = S.fromList [G.name geist | WeakStmtNominal geistList <- stmtList, (_, geist) <- geistList]
  forM stmtList $ \stmt -> do
    liftIO $ reportTrace h Report.PreTermPhase "preterm" stmt
    stmt' <- Infer.inferStmt h stmt
    when (any (`S.member` nominalNames) (getDefinedNames stmt')) $
      void $
        Unify.unifyCurrentConstraints h
    register h $ makeWeakRegistration stmt'
    return stmt'

getDefinedNames :: WeakStmt -> [DD.DefiniteDescription]
getDefinedNames stmt =
  case stmt of
    WeakStmtDefineTerm _ _ _ _ _ name _ _ _ _ _ ->
      [name]
    WeakStmtDefineType _ _ _ name _ _ _ _ _ ->
      [name]
    WeakStmtDefineResource _ _ name _ _ _ _ _ ->
      [name]
    _ ->
      []

requireBranchAgreement :: Handle -> App ()
requireBranchAgreement h = do
  obligationList <- liftIO $ BranchAgreement.get (branchAgreementHandle h)
  forM_ obligationList $ \obligation -> do
    thenType <- liftIO $ Type.lookup (typeHandle h) $ BranchAgreement.thenName obligation
    elseType <- liftIO $ Type.lookup (typeHandle h) $ BranchAgreement.elseName obligation
    case (thenType, elseType) of
      (Just (_ :< t1), Just (_ :< t2)) -> do
        let m = BranchAgreement.elseHint obligation
        liftIO $ Constraint.insert (constraintHandle h) (m :< t1) (m :< t2)
      (Nothing, _) ->
        raiseTypelessBranch h (BranchAgreement.thenHint obligation) $ BranchAgreement.thenName obligation
      (_, Nothing) ->
        raiseTypelessBranch h (BranchAgreement.elseHint obligation) $ BranchAgreement.elseName obligation

raiseTypelessBranch :: Handle -> Hint -> DD.DefiniteDescription -> App ()
raiseTypelessBranch h m dd = do
  raiseError m $
    "A name without a type cannot be supplied by a conditional import: `"
      <> ModulePath.renderDD (modulePathMap h) dd
      <> "`"

reportTrace :: Handle -> Report.TracePhase -> T.Text -> WeakStmt -> IO ()
reportTrace h phase stage stmt = do
  modulePathMap <- ModulePath.get $ Global.modulePathHandle (globalHandle h)
  case stmt of
    WeakStmtDefineTerm _ isDestinationPassing typeAttrs stmtKind _ name _ expParams _ cod body
      | Trace.matches (traceConfig h) modulePathMap phase name ->
          Logger.trace (Global.loggerHandle $ globalHandle h) $
            "[" <> stage <> "]\n" <> toTextDefinition stmtKind isDestinationPassing typeAttrs name expParams cod body
    _ ->
      return ()

toTextDefinition ::
  SK.StmtKindTerm WT.WeakType ->
  IsDestinationPassing ->
  S.Set VK.TypeAttr ->
  DD.DefiniteDescription ->
  [BinderF WT.WeakType] ->
  WT.WeakType ->
  WT.WeakTerm ->
  T.Text
toTextDefinition stmtKind isDestinationPassing typeAttrs name expParams cod body =
  T.unwords ([SK.toText stmtKind] ++ VK.reifyAttrs typeAttrs ++ [DD.localLocator name])
    <> "("
    <> T.intercalate ", " (map toTextBinder expParams)
    <> ") "
    <> toTextCodArrow isDestinationPassing
    <> " "
    <> Weak.toTextType cod
    <> " {\n"
    <> Weak.toTextIndented (Weak.Kit 1 True) body
    <> "\n}"

toTextCodArrow :: IsDestinationPassing -> T.Text
toTextCodArrow isDestinationPassing =
  if isDestinationPassing
    then "->>"
    else "->"

toTextBinder :: BinderF WT.WeakType -> T.Text
toTextBinder (_, _, x, ty) =
  Ident.toText' x <> ": " <> Weak.toTextType ty

synthesizeStmtList :: Handle -> Target -> [L.Log] -> TopLevelReferences -> [WeakStmt] -> App [Stmt]
synthesizeStmtList h t logs topLevelReferences stmtList = do
  liftIO (Constraint.get (constraintHandle h)) >>= Unify.unify h >>= liftIO . Hole.setTypeSubst (holeHandle h)
  (stmtList', affineErrorList) <- bimap concat concat . unzip <$> mapM (elaborateStmt h) stmtList
  let affineErrorList' = nubOrdOn (\lg -> (fmap logPosition (L.position lg), L.content lg)) affineErrorList
  unless (null affineErrorList') $ do
    throwError $ E.MakeError affineErrorList'
  liftIO $ mapM_ (reportTrace h Report.TermPhase "term" . weakenStmt) stmtList'
  mapM_ (detectCyclicTypes h) stmtList'
  generatedStmtList <- liftIO $ reverse <$> readIORef (pendingInstanceDefs h)
  register h $ mconcat $ map (makeRegistration (Just IntSet.empty)) generatedStmtList
  mapM_ (ensureEmbeddableInstance h) generatedStmtList
  let stmtList'' = stmtList' ++ generatedStmtList
  typeObligationList <- liftIO $ reverse <$> readIORef (typeObligations h)
  obligationErrorList <- concat <$> mapM (checkTypeObligation h) typeObligationList
  let obligationErrorList' = nubOrdOn (\lg -> (fmap logPosition (L.position lg), L.content lg)) obligationErrorList
  unless (null obligationErrorList') $ do
    throwError $ E.MakeError obligationErrorList'
  countSnapshot <- liftIO $ Gensym.getCount (gensymHandle h)
  localLogs <- liftIO $ LocalLogs.get (localLogsHandle h)
  let logs' = logs ++ localLogs
  Cache.saveDefinitionCache (globalHandle h) (pathHandle h) t (currentSource h) (cacheTimeStamp h) $
    Cache.DefinitionCache
      { Cache.stmtList = stmtList',
        Cache.instanceStmtList = generatedStmtList,
        Cache.knownTraceSiteIDs = Nothing,
        Cache.remarkList = logs',
        Cache.topLevelReferences = topLevelReferences,
        Cache.countSnapshot = countSnapshot
      }
  liftIO $ Tag.flushSuspended (tagHandle h)
  saveLocationTree h t
  insertRemarks h logs'
  return stmtList''

elaborateStmt :: Handle -> WeakStmt -> App ([Stmt], [L.Log])
elaborateStmt h stmt = do
  let h' = h {statementLabel = getStatementLabel stmt}
  (stmtList, remarks) <- elaborateStmt' h' stmt
  mapM_ (ensureEmbeddableStmt h') stmtList
  liftIO $ writeIORef (instanceTable h) mempty
  return (stmtList, remarks)

getStatementLabel :: WeakStmt -> T.Text
getStatementLabel stmt =
  case stmt of
    WeakStmtDefineTerm _ _ _ stmtKind _ x _ _ _ _ _ ->
      SK.toText stmtKind <> " " <> DD.bodyPathText x
    WeakStmtDefineType _ SK.Alias _ x _ _ _ _ _ ->
      "alias " <> DD.bodyPathText x
    WeakStmtDefineType _ SK.Data {} _ x _ _ _ _ _ ->
      "data " <> DD.bodyPathText x
    WeakStmtDefineResource _ _ dd _ _ _ _ _ ->
      "resource " <> DD.bodyPathText dd
    _ ->
      ""

elaborateStmt' :: Handle -> WeakStmt -> App ([Stmt], [L.Log])
elaborateStmt' h stmt = do
  case stmt of
    WeakStmtDefineTerm isConstLike isDestinationPassing typeAttrs stmtKind m x impParams expParams defaultParams codType e -> do
      stmtKind' <- elaborateStmtKindTerm h stmtKind
      impParams' <- mapM (elaborateWeakBinder h) impParams
      expParams' <- mapM (elaborateWeakBinder h) expParams
      defaultParams' <- forM defaultParams $ \(binder, value) -> do
        binder' <- elaborateWeakBinder h binder
        value' <- elaborate' h value
        return (binder', value')
      codType' <- elaborateType h codType
      let mDefKind = stmtKindToDefKind stmtKind defaultParams'
      e' <- elaborate' h e
      let allParams = impParams' ++ expParams' ++ map fst defaultParams'
      let inlineDefaultValue value =
            if SK.isDeferredStmtKind stmtKind
              then return value
              else inlineDefinition h m True allParams value
      case mDefKind of
        Just Definition.Define -> do
          defaultParamsForSelf <- forM defaultParams' $ \(binder, value) -> do
            value' <- inlineDefaultValue value
            return (binder, value')
          liftIO $
            Definition.insert
              (defHandle h)
              x
              impParams'
              expParams'
              defaultParamsForSelf
              e'
              codType'
              typeAttrs
              mDefKind
              IntSet.empty
        _ ->
          return ()
      remarks <- checkAffinity h $ makeFunctionTerm m impParams' expParams' defaultParams' codType' e'
      usesEmbed <- liftIO $ S.member x <$> readIORef (embeddingDefs h)
      let traceEnabled = shouldTraceDefinition mDefKind || usesEmbed
      e'' <-
        if not $ SK.isDeferredStmtKind stmtKind
          then inlineDefinition h m traceEnabled allParams e'
          else return e'
      impParams'' <- mapM (inlineBinder h) impParams'
      defaultParams'' <- forM defaultParams' $ \(binder, value) -> do
        binder' <- inlineBinder h binder
        value' <- inlineDefaultValue value
        return (binder', value')
      expParams'' <- mapM (inlineBinder h) expParams'
      codType'' <- inlineType h m codType'
      (eFinal, defaultParamsFinal, traceSiteIDs) <-
        liftIO $ prepareDefinitionTrace (Global.termTraceHandle $ globalHandle h) mDefKind e'' defaultParams''
      when isConstLike $ do
        let mBody :< _ = e'
        forM_ (TraceSites.findBlocker eFinal) $ raiseBlockedValue h mBody
      PublicSignature.checkStmt (globalHandle h) (Source.sourceModule $ currentSource h) $
        StmtDefineTerm isConstLike isDestinationPassing typeAttrs stmtKind' (SavedHint m) x impParams' expParams' defaultParams' codType' e'
      let result =
            StmtDefineTerm isConstLike isDestinationPassing typeAttrs stmtKind' (SavedHint m) x impParams'' expParams'' defaultParamsFinal codType'' eFinal
      register h $ makeRegistration (Just traceSiteIDs) result
      return ([result], remarks)
    WeakStmtDefineType isConstLike stmtKind m x impParams expParams defaultParams codType body -> do
      stmtKind' <- elaborateStmtKindType h stmtKind
      impParams' <- mapM (elaborateWeakBinder h) impParams
      defaultParams' <- forM defaultParams $ \(binder, value) -> do
        binder' <- elaborateWeakBinder h binder
        value' <- elaborate' h value
        return (binder', value')
      expParams' <- mapM (elaborateWeakBinder h) expParams
      codType' <- elaborateType h codType
      body' <- elaborateType h body
      impParams'' <- mapM (inlineBinder h) impParams'
      defaultParams'' <- forM defaultParams' $ \(binder, value) -> do
        binder' <- inlineBinder h binder
        value' <- inline h m value
        return (binder', value')
      expParams'' <- mapM (inlineBinder h) expParams'
      codType'' <- inlineType h m codType'
      body'' <- inlineType h m body'
      PublicSignature.checkStmt (globalHandle h) (Source.sourceModule $ currentSource h) $
        StmtDefineType isConstLike stmtKind' (SavedHint m) x impParams' expParams' defaultParams' codType' body'
      let result =
            StmtDefineType isConstLike stmtKind' (SavedHint m) x impParams'' expParams'' defaultParams'' codType'' body''
      register h $ makeRegistration Nothing result
      return ([result], [])
    WeakStmtDefineResource m attrs dd resourceID unitType discarder copier resourceSize -> do
      discarder' <- elaborate' h discarder
      copier' <- elaborate' h copier
      resourceSize' <- elaborate' h resourceSize
      remarks <- concat <$> mapM (checkAffinity h) [discarder', copier', resourceSize']
      unitType' <- elaborateType h unitType
      discarder'' <- inline h m discarder'
      copier'' <- inline h m copier'
      resourceSize'' <- inline h m resourceSize'
      let mSize :< _ = resourceSize'
      case Resource.layoutOf resourceSize'' of
        Just _ ->
          return ()
        Nothing ->
          raiseError mSize "Could not reduce the size of this resource into an integer"
      unitType'' <- inlineType h m unitType'
      let result = StmtDefineResource (SavedHint m) attrs dd resourceID unitType'' discarder'' copier'' resourceSize''
      register h $ makeRegistration Nothing result
      return ([result], remarks)
    WeakStmtTrope m name tropeEntryList -> do
      (tropeEntryList', remarks) <- unzip <$> mapM (elaborateTropeEntry h name) tropeEntryList
      let tropeStmt = StmtTrope (SavedHint m) name tropeEntryList'
      register h $ makeRegistration Nothing tropeStmt
      return ([tropeStmt], concat remarks)
    WeakStmtRule kind m dd -> do
      return ([StmtRule kind (SavedHint m) dd], [])
    WeakStmtNominal geistList -> do
      forM_ geistList $ \(tag, geist) ->
        when (isExpandedTag tag) $
          liftIO $
            Definition.insertDeclaredExpanded (defHandle h) (G.name geist)
      geistList' <- mapM (elaborateGeist h . snd) geistList
      mapM_ (PublicSignature.checkGeist (globalHandle h) (Source.sourceModule $ currentSource h)) geistList'
      return ([], [])
    WeakStmtForeign foreignList -> do
      foreignList' <- forM foreignList $ \(F.Foreign m externalName sig) -> do
        sig' <- mapM (getForeignBaseLowType h externalName foreignPrimTypes) sig
        return $ F.Foreign m externalName sig'
      return ([StmtForeign foreignList'], [])
    WeakStmtExpose exportList -> do
      exportList' <- forM exportList $ \(m, dd, extName) -> do
        ensureExposableName h m extName
        signature <- getExposedSignature h m dd
        return (SavedHint m, dd, extName, signature)
      return ([StmtExpose exportList'], [])
    WeakStmtNamespace m dd -> do
      return ([StmtNamespace (SavedHint m) dd], [])

elaborateGeist :: Handle -> G.Geist WT.WeakType -> App (G.Geist TM.Type)
elaborateGeist h (G.Geist {..}) = do
  impParams' <- mapM (elaborateWeakBinder h) impParams
  defaultParams' <- mapM (elaborateWeakBinder h) defaultParams
  expParams' <- mapM (elaborateWeakBinder h) expParams
  cod' <- elaborateType h cod
  return $ G.Geist {impParams = impParams', defaultParams = defaultParams', expParams = expParams', cod = cod', ..}

elaborateTropeEntry :: Handle -> DD.DefiniteDescription -> WeakTropeEntry -> App (TropeEntry, [L.Log])
elaborateTropeEntry h ownerName WeakTropeEntry {..} = do
  let m = weakTropeEntryHint
  targetArgs <- mapM (elaborateType h) weakTropeEntryTargetArgs
  expParams <- mapM (elaborateWeakBinder h) weakTropeEntryExpParams
  defaultParams <- mapM (elaborateWeakBinder h) weakTropeEntryDefaultParams
  codType <- elaborateType h weakTropeEntryCodType
  body <- elaborate' h weakTropeEntryBody
  remarks <- checkAffinity h $ makeFunctionTerm m [] (expParams ++ defaultParams) [] codType body
  let tropeEntry =
        TropeEntry
          { tropeEntryHint = SavedHint m,
            tropeEntryTargetName = weakTropeEntryTargetName,
            tropeEntryTargetArgs = targetArgs,
            tropeEntryExpParams = expParams,
            tropeEntryDefaultParams = defaultParams,
            tropeEntryIsDestinationPassing = weakTropeEntryIsDestinationPassing,
            tropeEntryCodType = codType,
            tropeEntryBody = body,
            tropeEntryHelperName = weakTropeEntryHelperName
          }
  PublicSignature.checkTropeEntry (globalHandle h) (Source.sourceModule $ currentSource h) ownerName tropeEntry
  targetArgs' <- mapM (inlineType h m) targetArgs
  expParams' <- mapM (inlineBinder h) expParams
  defaultParams' <- mapM (inlineBinder h) defaultParams
  codType' <- inlineType h m codType
  let tropeEntry' =
        tropeEntry
          { tropeEntryTargetArgs = targetArgs',
            tropeEntryExpParams = expParams',
            tropeEntryDefaultParams = defaultParams',
            tropeEntryCodType = codType'
          }
  return (tropeEntry', remarks)

checkAffinity :: Handle -> TM.Term -> App [L.Log]
checkAffinity h e = do
  affHandle <- liftIO $ EnsureAffinity.new h
  EnsureAffinity.ensureAffinity affHandle e

makeFunctionTerm ::
  Hint ->
  [BinderF TM.Type] ->
  [BinderF TM.Type] ->
  [(BinderF TM.Type, TM.Term)] ->
  TM.Type ->
  TM.Term ->
  TM.Term
makeFunctionTerm m impParams expParams defaultParams codType body = do
  let dummyAttr = AttrL.normal 0 codType
  m :< TM.PiIntro dummyAttr impParams expParams defaultParams body

ensureEmbeddableStmt :: Handle -> Stmt -> App ()
ensureEmbeddableStmt h stmt =
  case stmt of
    StmtDefineTerm _ _ _ stmtKind _ _ _ _ defaultParams _ e ->
      unless (SK.isDeferredStmtKind stmtKind) $
        mapM_ (ensureEmbeddable h) (e : map snd defaultParams)
    StmtDefineResource _ _ _ _ _ discarder copier resourceSize ->
      mapM_ (ensureEmbeddable h) [discarder, copier, resourceSize]
    StmtDefineType {} ->
      return ()
    StmtTrope {} ->
      return ()
    StmtRule {} ->
      return ()
    StmtForeign {} ->
      return ()
    StmtExpose {} ->
      return ()
    StmtNamespace {} ->
      return ()

ensureEmbeddableInstance :: Handle -> Stmt -> App ()
ensureEmbeddableInstance h stmt =
  case stmt of
    StmtDefineTerm _ _ _ _ _ x _ _ defaultParams _ e ->
      mapM_ (ensureEmbeddable (h {statementLabel = "instance " <> DD.bodyPathText x})) (e : map snd defaultParams)
    _ ->
      return ()

logPosition :: SavedHint -> (FilePath, Loc)
logPosition (SavedHint m) =
  (hintFilePath m, hintLocation m)

checkTypeObligation :: Handle -> TypeObligation -> App [L.Log]
checkTypeObligation h (TypeObligation spec site m t) = do
  attrs <- elaborateAttrSpec h m spec
  t' <- elaborateType h t
  fmap concat $ forM (S.toAscList attrs) $ \attr -> do
    result <- checkTypeAttr h attr m t'
    case result of
      Right () ->
        return []
      Left message ->
        return [L.newLog m LL.Error $ obligationErrorMessage attrs attr site message]

checkTypeAttr :: Handle -> VK.TypeAttr -> Hint -> TM.Type -> App (Either T.Text ())
checkTypeAttr h attr m t =
  case attr of
    VK.Sized ->
      fmap (const ()) <$> resolveMixedOrError h S.empty m t
    VK.Actual ->
      checkStructuralAttr h attr S.empty m t
    VK.Sync ->
      checkStructuralAttr h attr S.empty m t

obligationErrorMessage :: S.Set VK.TypeAttr -> VK.TypeAttr -> ObligationSite -> T.Text -> T.Text
obligationErrorMessage attrs attr site message =
  case site of
    SourcePassingParam ->
      "A source-passing parameter cannot have " <> message <> "."
    DestinationPassingResult ->
      "A destination-passing result cannot have " <> message <> "."
    Instantiation ->
      "A parameter declared `" <> VK.reifyAttr attr <> "` cannot be instantiated with " <> message <> "."
    LiftTarget ->
      "`lift` cannot be used on " <> message <> "."
    InlineField ->
      "An inline field cannot have " <> message <> "."
    Capture closureKind x ->
      describeClosureKind closureKind <> " with `" <> T.unwords (VK.reifyAttrs attrs) <> "` cannot capture `" <> Ident.toText x <> "` of " <> message <> "."
    SwitchKey ->
      describeClosureKind CodeClosure <> " with `" <> T.unwords (VK.reifyAttrs attrs) <> "` cannot use a key of " <> message <> "."

describeClosureKind :: ClosureKind -> T.Text
describeClosureKind closureKind =
  case closureKind of
    FunctionClosure ->
      "A function"
    CodeClosure ->
      "Code"

declareTypeAttrs :: Handle -> VK.VarKind -> Ident -> App ()
declareTypeAttrs h k x = do
  let attrs = VK.typeAttrs k
  unless (S.null attrs) $
    liftIO $
      modifyIORef' (attributedTypeVars h) $
        IntMap.insertWith S.union (Ident.toInt x) attrs

hasTypeAttr :: Handle -> VK.TypeAttr -> Ident -> App Bool
hasTypeAttr h attr x = do
  attrMap <- liftIO $ readIORef (attributedTypeVars h)
  return $ maybe False (S.member attr) $ IntMap.lookup (Ident.toInt x) attrMap

undeclaredTypeVarMessage :: VK.TypeAttr -> Ident -> T.Text
undeclaredTypeVarMessage attr x =
  "the type variable `" <> Ident.toText x <> "`, which is not declared `" <> VK.reifyAttr attr <> "`"

checkStructuralAttr :: Handle -> VK.TypeAttr -> S.Set DD.DefiniteDescription -> Hint -> TM.Type -> App (Either T.Text ())
checkStructuralAttr h attr dataNameSet m t = do
  t' <- inlineType h m t
  case t' of
    _ :< TM.Tau ->
      return $ Right ()
    _ :< TM.Data _ dataName dataArgs -> do
      let dataNameSet' = S.insert dataName dataNameSet
      resultFromArgs <- checkStructuralAttrList h attr dataNameSet' m dataArgs
      case resultFromArgs of
        Left message ->
          return $ Left message
        Right ()
          | S.member dataName dataNameSet ->
              return $ Right ()
          | otherwise -> do
              consInfoList <- TypeUtil.instantiateConsInfoList h m dataName dataArgs
              forM_ (concatMap DI.consImpParams consInfoList) $ \(_, k, x, _) ->
                declareTypeAttrs h k x
              let consParamTypes = map (\(_, _, _, consParamType) -> consParamType) $ concatMap DI.consParams consInfoList
              checkStructuralAttrList h attr dataNameSet' m consParamTypes
    _ :< TM.Box tInner ->
      checkStructuralAttr h attr dataNameSet m tInner
    _ :< TM.BoxNoema tInner
      | VK.isPreservedByNoema attr ->
          checkStructuralAttr h attr dataNameSet m tInner
    _ :< TM.Pi _ attrs _ _ _ _
      | S.member attr attrs ->
          return $ Right ()
    _ :< TM.Code attrs _
      | S.member attr attrs ->
          return $ Right ()
    _ :< TM.Embed _ ->
      return $ Right ()
    _ :< TM.PrimType {} ->
      return $ Right ()
    _ :< TM.Void ->
      return $ Right ()
    _ :< TM.Resource dd _ -> do
      hasAttr <- liftIO $ Resource.hasAttr (Global.resourceHandle (globalHandle h)) attr dd
      if hasAttr
        then return $ Right ()
        else return $ Left $ "the resource `" <> showDD h dd <> "`, which is not declared `" <> VK.reifyAttr attr <> "`"
    _ :< TM.TyVar x -> do
      hasAttr <- hasTypeAttr h attr x
      if hasAttr
        then return $ Right ()
        else return $ Left $ undeclaredTypeVarMessage attr x
    _ ->
      return $ Left $ "the type `" <> toTextType (weakenType t') <> "`, which is not `" <> VK.reifyAttr attr <> "`"

checkStructuralAttrList :: Handle -> VK.TypeAttr -> S.Set DD.DefiniteDescription -> Hint -> [TM.Type] -> App (Either T.Text ())
checkStructuralAttrList h attr dataNameSet m ts =
  case ts of
    [] ->
      return $ Right ()
    t : rest -> do
      result <- checkStructuralAttr h attr dataNameSet m t
      case result of
        Left message ->
          return $ Left message
        Right () ->
          checkStructuralAttrList h attr dataNameSet m rest

makeRegistration :: Maybe IntSet.IntSet -> Stmt -> Registration
makeRegistration knownTraceSiteIDs stmt =
  makeTermRegistration knownTraceSiteIDs stmt <> makeWeakRegistration (weakenStmt stmt)

makeTermRegistration :: Maybe IntSet.IntSet -> Stmt -> Registration
makeTermRegistration knownTraceSiteIDs stmt =
  case stmt of
    StmtDefineTerm isConstLike isDestinationPassing typeAttrs stmtKind (SavedHint m) f impParams expParams defaultParams t e -> do
      let traceSiteIDs = fromMaybe (TraceSites.traceIDSet e) knownTraceSiteIDs
      let piType = m :< TM.Pi (PK.fromStmtKind stmtKind isConstLike isDestinationPassing) typeAttrs impParams expParams (map fst defaultParams) t
      let defKind = stmtKindToDefKind stmtKind defaultParams
      mempty
        { typeEntries = [(f, weakenType piType)],
          definitionEntries = Definition.makeEntry f impParams expParams defaultParams e t typeAttrs defKind traceSiteIDs
        }
    StmtDefineType isConstLike stmtKind (SavedHint m) f impParams expParams defaultParams t body -> do
      let allParams = impParams ++ expParams ++ map fst defaultParams
      let piType = m :< TM.Pi (PK.Normal isConstLike) S.empty impParams expParams (map fst defaultParams) t
      mempty
        { typeEntries = [(f, weakenType piType)],
          dataInfoEntries = makeDataInfoEntries f stmtKind,
          typeDefEntries = [(f, TypeDef.TypeDefInfo allParams body)]
        }
    StmtDefineResource (SavedHint m) attrs dd resourceID _ _ _ resourceSize ->
      mempty
        { typeEntries = [(dd, weakenType (m :< TM.Pi (PK.Normal True) S.empty [] [] [] (m :< TM.Tau)))],
          typeDefEntries = [(dd, TypeDef.TypeDefInfo [] (m :< TM.Resource dd resourceID))],
          resourceEntries = [(dd, Resource.ResourceInfo layout attrs) | layout <- toList $ Resource.layoutOf resourceSize]
        }
    StmtTrope _ name tropeEntryList ->
      mempty {tropeEntries = [(name, tropeEntryList)]}
    StmtRule {} ->
      mempty
    StmtForeign _ ->
      mempty
    StmtExpose _ ->
      mempty
    StmtNamespace {} ->
      mempty

makeWeakRegistration :: WeakStmt -> Registration
makeWeakRegistration stmt = do
  case stmt of
    WeakStmtDefineTerm {} ->
      mempty
    WeakStmtDefineType _ stmtKind _ f impParams expParams defaultParams _ body -> do
      let params = impParams ++ expParams ++ map fst defaultParams
      mempty
        { weakTypeDefEntries = [(f, WeakTypeDef.TypeDef params body)],
          weakDataInfoEntries = makeDataInfoEntries f stmtKind
        }
    WeakStmtDefineResource m _ dd resourceID _ _ _ _ -> do
      let resourceType = m :< WT.Resource dd resourceID
      mempty {weakTypeDefEntries = [(dd, WeakTypeDef.TypeDef [] resourceType)]}
    WeakStmtTrope {} ->
      mempty
    WeakStmtNominal {} ->
      mempty
    WeakStmtRule {} ->
      mempty
    WeakStmtForeign foreignList ->
      mempty {foreignEntries = map (\(F.Foreign _ externalName sig) -> (DN.External externalName, sig)) foreignList}
    WeakStmtExpose {} ->
      mempty
    WeakStmtNamespace {} ->
      mempty

makeDataInfoEntries ::
  DD.DefiniteDescription ->
  SK.StmtKindType t ->
  [(DD.DefiniteDescription, DI.DataInfo (BinderF t))]
makeDataInfoEntries dataName stmtKind =
  case stmtKind of
    SK.Data _ dataParams consInfoList ->
      [ ( dataName,
          DI.DataInfo
            { DI.dataParams = dataParams,
              DI.consInfoList = map snd consInfoList
            }
        )
      ]
    _ ->
      []

elaborateStmtKindTerm :: Handle -> SK.StmtKindTerm WT.WeakType -> App (SK.StmtKindTerm TM.Type)
elaborateStmtKindTerm h stmtKind =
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
    SK.Main t -> do
      t' <- elaborateType h t
      return $ SK.Main t'
    SK.DataIntro keys ->
      return $ SK.DataIntro keys

elaborateStmtKindType :: Handle -> SK.StmtKindType WT.WeakType -> App (SK.StmtKindType TM.Type)
elaborateStmtKindType h stmtKind =
  case stmtKind of
    SK.Alias ->
      return SK.Alias
    SK.Data dataName dataParams consInfoList -> do
      dataParams' <- mapM (elaborateWeakBinder h) dataParams
      dataParams'' <- mapM (inlineBinder h) dataParams'
      consInfoList' <- forM consInfoList $ \(savedHint, consInfo) -> do
        consImpParams' <- mapM (elaborateWeakBinder h) (DI.consImpParams consInfo)
        consImpParams'' <- mapM (inlineBinder h) consImpParams'
        consParams' <- mapM (elaborateWeakBinder h) (DI.consParams consInfo)
        consParams'' <- mapM (inlineBinder h) consParams'
        layouts <- mapM (resolveFieldLayout h) consParams''
        let consInfo' =
              consInfo {DI.consImpParams = consImpParams'', DI.consParams = consParams'', DI.consParamLayouts = layouts}
        return (savedHint, consInfo')
      return $ SK.Data dataName dataParams'' consInfoList'

resolveFieldLayout :: Handle -> BinderF TM.Type -> App CL.FieldStorage
resolveFieldLayout h (m, k, _, t) =
  if VK.isSource k
    then do
      result <- resolveMixedOrError h S.empty m t
      case result of
        Right (StaticBytes byteSize chunkLimit) ->
          return $ CL.StoredFlat $ CL.chunkSizes chunkLimit byteSize
        Right RuntimeSize ->
          raiseError m $ inlineFieldError "a type variable whose size is not known until run time"
        Left message ->
          raiseError m $ inlineFieldError message
    else do
      let globalDataHandle = Global.dataHandle (globalHandle h)
      CL.StoredDirect <$> StorageWidth.storageWidthOf globalDataHandle (optDataHandle h) (termSubstHandle h) m t

inlineFieldError :: T.Text -> T.Text
inlineFieldError =
  obligationErrorMessage (S.singleton VK.Sized) VK.Sized InlineField

data InlineSize
  = StaticBytes Int Int
  | RuntimeSize

getClosureSize :: Handle -> InlineSize
getClosureSize h = do
  let closureLayout = DI.closureLayout (dataSizeOf h)
  StaticBytes (CL.cellByteSize closureLayout) (DI.closureAlignment (dataSizeOf h))

resolveMixedOrError :: Handle -> S.Set DD.DefiniteDescription -> Hint -> TM.Type -> App (Either T.Text InlineSize)
resolveMixedOrError h visited m ty = do
  ty' <- inlineType h m ty
  case ty' of
    _ :< TM.Data _ dataName dataArgs -> do
      optDataOrNone <- liftIO $ OptimizableData.lookup (optDataHandle h) dataName
      case optDataOrNone of
        Just OD.Enum ->
          return $ Left $ "the enum `" <> showDD h dataName <> "`"
        Just OD.Unary ->
          if S.member dataName visited
            then return $ Left $ cannotMixRecursiveMessage h dataName
            else do
              innerType <- specializeUnaryDataType h m dataName dataArgs
              resolveMixedOrError h (S.insert dataName visited) m innerType
        Nothing ->
          if S.member dataName visited
            then return $ Left $ cannotMixRecursiveMessage h dataName
            else do
              dataInfo <- TypeUtil.lookupDataInfoFullOrError h m dataName
              let shape = DI.cellShape (dataSizeOf h) dataInfo
              return $ Right $ StaticBytes (DI.shapeByteSize shape) (DI.shapeAlignment shape)
    _ :< TM.Resource dataName _ -> do
      resourceSizeOrNone <- liftIO $ Resource.lookup (Global.resourceHandle (globalHandle h)) dataName
      case resourceSizeOrNone of
        Just (Resource.Flattened byteSize) ->
          return $ Right $ StaticBytes byteSize CL.maxChunkSize
        Just Resource.Direct ->
          return $ Left $ "the resource `" <> showDD h dataName <> "`, whose size is not fixed"
        Nothing ->
          return $ Left $ "the resource `" <> showDD h dataName <> "`, whose size is not known"
    _ :< TM.Pi {} ->
      return $ Right $ getClosureSize h
    _ :< TM.Tau ->
      cannotMixFieldType "the type universe"
    _ :< TM.TyVar x -> do
      isSized <- hasTypeAttr h VK.Sized x
      if isSized
        then return $ Right RuntimeSize
        else return $ Left $ undeclaredTypeVarMessage VK.Sized x
    _ :< TM.TyVarGlobal {} ->
      cannotMixFieldType "a nominal type"
    _ :< TM.TyApp {} ->
      cannotMixFieldType "a nominal type"
    _ :< TM.Box tInner ->
      resolveMixedOrError h visited m tInner
    _ :< TM.BoxNoema {} ->
      cannotMixFieldType "a noema type"
    _ :< TM.Embed {} ->
      cannotMixFieldType "an embedded value type"
    _ :< TM.Code {} ->
      return $ Right $ getClosureSize h
    _ :< TM.PrimType {} ->
      cannotMixFieldType "a primitive type"
    _ :< TM.Void ->
      cannotMixFieldType "the void type"

cannotMixFieldType :: T.Text -> App (Either T.Text InlineSize)
cannotMixFieldType typeDesc =
  return $ Left typeDesc

cannotMixRecursiveMessage :: Handle -> DD.DefiniteDescription -> T.Text
cannotMixRecursiveMessage h dataName =
  "the recursive type `" <> showDD h dataName <> "`"

dataSizeOf :: Handle -> DS.DataSize
dataSizeOf h =
  Platform.getDataSize $ platformHandle h

specializeUnaryDataType :: Handle -> Hint -> DD.DefiniteDescription -> [TM.Type] -> App TM.Type
specializeUnaryDataType h m dataName dataArgs = do
  dataInfo <- TypeUtil.lookupDataInfoFullOrError h m dataName
  DataInfo.specializeUnary (termSubstHandle h) m dataName dataInfo dataArgs

detectCyclicTypes :: Handle -> Stmt -> App ()
detectCyclicTypes h stmt =
  case stmt of
    StmtDefineType _ _ (SavedHint m) name _ _ _ _ t ->
      detectCyclicType' h m name IntMap.empty S.empty t
    _ ->
      return ()

data UnaryArg = UnaryArg
  { unaryArgExpanding :: S.Set DD.DefiniteDescription,
    unaryArgType :: TM.Type
  }

detectCyclicType' ::
  Handle ->
  Hint ->
  DD.DefiniteDescription ->
  IntMap.IntMap UnaryArg ->
  S.Set DD.DefiniteDescription ->
  TM.Type ->
  App ()
detectCyclicType' h m seed unaryArgs expanding t = do
  t' <- inlineType h m t
  case t' of
    _ :< TM.TyVar x
      | Just unaryArg <- IntMap.lookup (Ident.toInt x) unaryArgs ->
          detectCyclicType' h m seed unaryArgs (unaryArgExpanding unaryArg) (unaryArgType unaryArg)
    _ :< TM.Box t'' ->
      detectCyclicType' h m seed unaryArgs expanding t''
    _ :< TM.Data _ name args -> do
      od <- liftIO $ OptimizableData.lookup (optDataHandle h) name
      case od of
        Just OD.Enum ->
          return ()
        Just OD.Unary -> do
          if S.member name expanding
            then raiseError m $ recursiveTypeMessage h seed
            else do
              argVars <- liftIO $ mapM (const $ Gensym.newAnonymousIdent (gensymHandle h)) args
              let newArgs = IntMap.fromList $ zipWith (\x arg -> (Ident.toInt x, UnaryArg expanding arg)) argVars args
              innerType <- specializeUnaryDataType h m name $ map (\x -> m :< TM.TyVar x) argVars
              detectCyclicType' h m seed (IntMap.union newArgs unaryArgs) (S.insert name expanding) innerType
        Nothing ->
          mapM_ (detectCyclicType' h m seed unaryArgs expanding) args
    mApp :< TM.TyApp (_ :< TM.TyVar x) args
      | Just unaryArg <- IntMap.lookup (Ident.toInt x) unaryArgs ->
          detectCyclicType' h m seed unaryArgs expanding (mApp :< TM.TyApp (unaryArgType unaryArg) args)
    _ :< TM.TyApp _ args ->
      mapM_ (detectCyclicType' h m seed unaryArgs expanding) args
    _ ->
      return ()

recursiveTypeMessage :: Handle -> DD.DefiniteDescription -> T.Text
recursiveTypeMessage h name =
  "the type `" <> showDD h name <> "` expands endlessly"

showDD :: Handle -> DD.DefiniteDescription -> T.Text
showDD h =
  ModulePath.renderDD (modulePathMap h)

elaborate' :: Handle -> WT.WeakTerm -> App TM.Term
elaborate' h term = do
  case term of
    m :< WT.Var x ->
      return $ m :< TM.Var x
    m :< WT.VarGlobal name arity ->
      return $ m :< TM.VarGlobal name arity
    m :< WT.PiIntro kind impParams expParams defaultParams e -> do
      kind' <- elaborateLamAttr h m kind
      impParams' <- mapM (elaborateWeakBinder h) impParams
      defaultParams' <- forM defaultParams $ \(binder, value) -> do
        binder' <- elaborateWeakBinder h binder
        value' <- elaborate' h value
        return (binder', value')
      expParams' <- mapM (elaborateWeakBinder h) expParams
      e' <- elaborate' h e
      return $ m :< TM.PiIntro kind' impParams' expParams' defaultParams' e'
    m :< WT.PiElim spec e impArgs expArgs defaultArgs -> do
      conv <- case spec of
        CCS.Resolved resolvedConv ->
          CC.traverseTypes (elaborateType h) resolvedConv
        CCS.AsMarked {} ->
          raiseCritical m "Kernel.Elaborate.Elaborate.elaborate': found an unresolved calling convention"
      e' <- elaborate' h e
      let impArgs' = toList impArgs
      impArgs'' <- mapM (elaborateType h) impArgs'
      expArgs' <- mapM (elaborate' h) expArgs
      defaultArgs' <- case defaultArgs of
        DefaultArgs.Aligned args ->
          mapM (traverse (elaborate' h)) args
        DefaultArgs.ByKey _ ->
          raiseCritical m "Kernel.Elaborate.Elaborate.elaborate': found a remaining `ByKey` default argument"
      return $ m :< TM.PiElim noTrace conv e' impArgs'' expArgs' defaultArgs'
    m :< WT.PiElimExact {} -> do
      raiseCritical m "Kernel.Elaborate.Elaborate.elaborate': found a remaining `exact`"
    m :< WT.DataIntro attr consName dataArgs consImpArgs consArgs -> do
      dataArgs' <- mapM (elaborateType h) dataArgs
      consImpArgs' <- mapM (elaborateType h) consImpArgs
      consArgs' <- mapM (elaborate' h) consArgs
      return $ m :< TM.DataIntro attr consName dataArgs' consImpArgs' consArgs'
    m :< WT.DataElim isNoetic oets tree -> do
      let (os, es, ts) = unzip3 oets
      es' <- mapM (elaborate' h) es
      ts' <- mapM (elaborateType h) ts
      rootCursor <- liftIO $ Gensym.newAnonymousIdent (gensymHandle h)
      let rootElem = (rootCursor, (Nothing, True, os))
      tree' <- elaborateDecisionTree h [rootElem] m m tree
      when (DT.isUnreachable tree') $ do
        forM_ ts' $ \t -> do
          t' <- TypeUtil.reduceWeakType h (weakenType t) >>= elaborateType h
          switchSpec <- getSwitchSpec h m t'
          case switchSpec of
            LiteralSwitch -> do
              raiseEmptyNonExhaustivePatternMatching m
            ConsSwitch consList -> do
              unless (null consList) $
                raiseEmptyNonExhaustivePatternMatching m
      return $ m :< TM.DataElim noTrace isNoetic (zip3 os es' ts') tree'
    m :< WT.BoxIntro letSeq e -> do
      letSeq' <- mapM (elaborateLet h) letSeq
      e' <- elaborate' h e
      return $ m :< TM.BoxIntro noTrace letSeq' e'
    m :< WT.BoxIntroLift mt e -> do
      e' <- elaborate' h e
      t <- elaborateActualityMarkerType h m mt
      return $ m :< TM.BoxIntroLift t e'
    m :< WT.EmbedIntro e -> do
      e' <- elaborate' h e
      return $ m :< TM.EmbedIntro e'
    m :< WT.BoxElim castSeq mxt e1 uncastSeq e2 -> do
      castSeq' <- mapM (elaborateLet h) castSeq
      mxt' <- elaborateWeakBinder h mxt
      e1' <- elaborate' h e1
      uncastSeq' <- mapM (elaborateLet h) uncastSeq
      e2' <- elaborate' h e2
      return $ m :< TM.BoxElim noTrace castSeq' mxt' e1' uncastSeq' e2'
    m :< WT.CodeIntro codeVariant spec e -> do
      _ <- elaborateAttrSpec h m spec
      e' <- elaborate' h e
      return $ m :< TM.CodeIntro codeVariant e'
    m :< WT.CodeElim e -> do
      e' <- elaborate' h e
      return $ m :< TM.CodeElim noTrace e'
    m :< WT.TauIntro ty -> do
      ty' <- elaborateType h ty
      return $ m :< TM.TauIntro ty'
    m :< WT.TauElim (mx, k, x) e1 e2 -> do
      e1' <- elaborate' h e1
      e2' <- elaborate' h e2
      return $ m :< TM.TauElim noTrace (mx, k, x) e1' e2'
    m :< WT.Let (mx, k, x, t) e1 e2 -> do
      e1' <- elaborate' h e1
      t' <- TypeUtil.reduceWeakType h t >>= elaborateType h
      e2' <- elaborate' h e2
      return $ m :< TM.Let (mx, k, x, t') e1' e2'
    m :< WT.LetRec kind attr (mx, k, x, t) impParams expParams defaultParams e cont -> do
      attr' <- elaborateLamAttr h m attr
      t' <- TypeUtil.reduceWeakType h t >>= elaborateType h
      impParams' <- mapM (elaborateWeakBinder h) impParams
      expParams' <- mapM (elaborateWeakBinder h) expParams
      defaultParams' <- mapM (elaborateLet h) defaultParams
      e' <- elaborate' h e
      cont' <- elaborate' h cont
      let lamKind = LK.Fix kind (LK.getIsDestinationPassing (AttrL.lamKind attr')) (mx, VK.normal, x, LK.getCodType (AttrL.lamKind attr'))
      let fix = m :< TM.PiIntro (attr' {AttrL.lamKind = lamKind}) impParams' expParams' defaultParams' e'
      return $ m :< TM.Let (mx, k, x, t') fix cont'
    m :< WT.LetType {} ->
      raiseCritical m "Kernel.Elaborate.Elaborate.elaborate': found a type binding that inference should have removed"
    m :< WT.Invoke tropeNames body -> do
      body' <- elaborate' h body
      return $ m :< TM.Invoke tropeNames body'
    m :< WT.Prim primValue -> do
      primValue' <- elaboratePrimValue h m primValue
      return $ m :< TM.Prim primValue'
    m :< WT.Magic (M.WeakMagic magic) -> do
      case magic of
        M.LowMagic lowMagic ->
          case lowMagic of
            LM.External domList cod name args varArgs -> do
              domList' <- mapM (getBaseLowType h) domList
              cod' <- case cod of
                FCT.Cod t -> do
                  t' <- getBaseLowType h t
                  return $ FCT.Cod t'
                FCT.Void ->
                  return FCT.Void
              args' <- mapM (elaborate' h) args
              let (vArgs, vTypes) = unzip varArgs
              vArgs' <- mapM (elaborate' h) vArgs
              vTypes' <- mapM (getForeignBaseLowType h name variadicPrimTypes) vTypes
              let varArgs' = zip vArgs' vTypes'
              return $ m :< TM.Magic noTrace (M.LowMagic $ LM.External domList' cod' name args' varArgs')
            LM.Cast from to value -> do
              from' <- elaborateType h from
              to' <- elaborateType h to
              value' <- elaborate' h value
              return $ m :< TM.Magic noTrace (M.LowMagic $ LM.Cast from' to' value')
            LM.Store t unit value pointer -> do
              t' <- getBaseLowType h t
              unit' <- elaborateType h unit
              value' <- elaborate' h value
              pointer' <- elaborate' h pointer
              return $ m :< TM.Magic noTrace (M.LowMagic $ LM.Store t' unit' value' pointer')
            LM.Load t pointer -> do
              t' <- getBaseLowType h t
              pointer' <- elaborate' h pointer
              return $ m :< TM.Magic noTrace (M.LowMagic $ LM.Load t' pointer')
            LM.Shift pointer offset -> do
              pointer' <- elaborate' h pointer
              offset' <- elaborate' h offset
              return $ m :< TM.Magic noTrace (M.LowMagic $ LM.Shift pointer' offset')
            LM.Alloca t size -> do
              t' <- getBaseLowType h t
              size' <- elaborate' h size
              return $ m :< TM.Magic noTrace (M.LowMagic $ LM.Alloca t' size')
            LM.Global name t -> do
              t' <- getBaseLowType h t
              return $ m :< TM.Magic noTrace (M.LowMagic $ LM.Global name t')
            LM.OpaqueValue e -> do
              e' <- elaborate' h e
              return $ m :< TM.Magic noTrace (M.LowMagic $ LM.OpaqueValue e')
            LM.CallType func arg1 arg2 arg3 -> do
              func' <- elaborate' h func
              arg1' <- elaborate' h arg1
              arg2' <- elaborate' h arg2
              arg3' <- elaborate' h arg3
              return $ m :< TM.Magic noTrace (M.LowMagic $ LM.CallType func' arg1' arg2' arg3')
        M.Calloc sizeType num size -> do
          sizeType' <- elaborateType h sizeType
          num' <- elaborate' h num
          size' <- elaborate' h size
          return $ m :< TM.Magic noTrace (M.Calloc sizeType' num' size')
        M.Malloc sizeType size -> do
          sizeType' <- elaborateType h sizeType
          size' <- elaborate' h size
          return $ m :< TM.Magic noTrace (M.Malloc sizeType' size')
        M.MallocOpaque sizeType size -> do
          sizeType' <- elaborateType h sizeType
          size' <- elaborate' h size
          return $ m :< TM.Magic noTrace (M.MallocOpaque sizeType' size')
        M.Realloc sizeType ptr size -> do
          sizeType' <- elaborateType h sizeType
          ptr' <- elaborate' h ptr
          size' <- elaborate' h size
          return $ m :< TM.Magic noTrace (M.Realloc sizeType' ptr' size')
        M.Free unitType ptr -> do
          unitType' <- elaborateType h unitType
          ptr' <- elaborate' h ptr
          return $ m :< TM.Magic noTrace (M.Free unitType' ptr')
        M.InspectType mid typeValueExpr typeExpr -> do
          typeValueExpr' <- elaborateType h typeValueExpr
          typeExpr' <- elaborateType h typeExpr
          return $ m :< TM.Magic noTrace (M.InspectType mid typeValueExpr' typeExpr')
        M.EqType moduleID typeExpr1 typeExpr2 -> do
          typeExpr1' <- elaborateType h typeExpr1
          typeExpr2' <- elaborateType h typeExpr2
          return $ m :< TM.Magic noTrace (M.EqType moduleID typeExpr1' typeExpr2')
        M.ShowType typeExpr -> do
          typeExpr' <- elaborateType h typeExpr
          return $ m :< TM.Magic noTrace (M.ShowType typeExpr')
        M.TextCons rune text -> do
          rune' <- elaborate' h rune
          text' <- elaborate' h text
          return $ m :< TM.Magic noTrace (M.TextCons rune' text')
        M.TextUncons mid text -> do
          text' <- elaborate' h text
          return $ m :< TM.Magic noTrace (M.TextUncons mid text')
        M.MakeSwitch mid key fallback clauses -> do
          key' <- elaborate' h key
          fallback' <- elaborate' h fallback
          clauses' <- elaborate' h clauses
          return $ m :< TM.Magic noTrace (M.MakeSwitch mid key' fallback' clauses')
        M.FreeVariables mid code -> do
          code' <- elaborate' h code
          return $ m :< TM.Magic noTrace (M.FreeVariables mid code')
        M.CompileError msg -> do
          msg' <- elaborate' h msg
          return $ m :< TM.Magic noTrace (M.CompileError msg')
        M.GetOriginFileName -> do
          return $ m :< TM.Magic noTrace M.GetOriginFileName
        M.GetOriginLine -> do
          return $ m :< TM.Magic noTrace M.GetOriginLine
        M.GetOriginColumn -> do
          return $ m :< TM.Magic noTrace M.GetOriginColumn
    m :< WT.Annotation remarkLevel annot e -> do
      e' <- elaborate' h e
      case annot of
        AN.Type t -> do
          t' <- elaborateType h t
          let message = "Admitted: `" <> toTextType (weakenType t') <> "`"
          let typeRemark = L.newLog m remarkLevel message
          liftIO $ LocalLogs.insert (localLogsHandle h) typeRemark
          return e'

elaborateActualityMarkerType :: Handle -> Hint -> Maybe WT.WeakType -> App TM.Type
elaborateActualityMarkerType h m mt =
  case mt of
    Just t ->
      elaborateType h t
    Nothing ->
      raiseCritical m "Found an untyped actuality marker during elaboration"

elaborateType :: Handle -> WT.WeakType -> App TM.Type
elaborateType h ty =
  case ty of
    m :< WT.Tau ->
      return $ m :< TM.Tau
    m :< WT.TyVar x ->
      return $ m :< TM.TyVar x
    m :< WT.TyVarGlobal attr name ->
      return $ m :< TM.TyVarGlobal attr name
    m :< WT.TyApp t args -> do
      t' <- elaborateType h t
      args' <- mapM (elaborateType h) args
      return $ m :< TM.TyApp t' args'
    m :< WT.Pi piKind piAttrs impParams expParams defaultParams t -> do
      impParams' <- mapM (elaborateWeakBinder h) impParams
      expParams' <- mapM (elaborateWeakBinder h) expParams
      defaultParams' <- mapM (elaborateWeakBinder h) defaultParams
      t' <- elaborateType h t
      piAttrs' <- elaborateAttrSpec h m piAttrs
      return $ m :< TM.Pi piKind piAttrs' impParams' expParams' defaultParams' t'
    m :< WT.Data attr name es -> do
      es' <- mapM (elaborateType h) es
      return $ m :< TM.Data attr name es'
    m :< WT.Box t -> do
      t' <- elaborateType h t
      return $ m :< TM.Box t'
    m :< WT.BoxNoema t -> do
      t' <- elaborateType h t
      return $ m :< TM.BoxNoema t'
    m :< WT.Embed t -> do
      t' <- elaborateType h t
      return $ m :< TM.Embed t'
    m :< WT.Code spec t -> do
      attrs <- elaborateAttrSpec h m spec
      t' <- elaborateType h t
      return $ m :< TM.Code attrs t'
    m :< WT.PrimType pt ->
      return $ m :< TM.PrimType pt
    m :< WT.Void ->
      return $ m :< TM.Void
    m :< WT.Resource dd resourceID -> do
      return $ m :< TM.Resource dd resourceID
    m :< WT.TypeHole hole es -> do
      fillHole h m hole es >>= elaborateType h

elaboratePrimValue :: Handle -> Hint -> WPV.WeakPrimValue WT.WeakType -> App (PV.PrimValue TM.Type)
elaboratePrimValue h m primValue =
  case primValue of
    WPV.Int t x -> do
      (intSize, t') <- getIntLiteralSize h m x t
      return $ PV.Int t' intSize (Wrap.unsignedOf intSize x)
    WPV.Float t x -> do
      (size, t') <- getFloatLiteralSize h m x t
      let rounded = roundExactFloat size x
      case x of
        Finite {}
          | isInfinite rounded ->
              raiseError m $ "This float literal is too large for `" <> PrimType.toText (PT.Float size) <> "`"
        _ ->
          return $ PV.Float t' size rounded
    WPV.Op op ->
      return $ PV.Op op
    WPV.String coreModuleID t bytes -> do
      elaborateStringLiteral h m coreModuleID bytes t
    WPV.NoeticString t text -> do
      t' <- elaborateType h t
      return $ PV.NoeticString t' text
    WPV.NoeticBinary t bytes -> do
      t' <- elaborateType h t
      return $ PV.NoeticBinary t' bytes
    WPV.Text text ->
      return $ PV.Text text
    WPV.Blob bytes ->
      return $ PV.Blob bytes
    WPV.Rune r ->
      return $ PV.Rune r

type UnwrappedTypes =
  S.Set DD.DefiniteDescription

getBaseLowType :: Handle -> WT.WeakType -> App BLT.BaseLowType
getBaseLowType h t@(mt :< _) =
  getBaseLowTypeUnwrapping h mt S.empty t

getBaseLowTypeUnwrapping :: Handle -> Hint -> UnwrappedTypes -> WT.WeakType -> App BLT.BaseLowType
getBaseLowTypeUnwrapping h m unwrapped t = do
  t' <- TypeUtil.reduceWeakType h t >>= elaborateType h
  case t' of
    _ :< TM.PrimType (PT.Int size) ->
      return $ BLT.PrimNum $ BPT.Int $ BPT.Explicit size
    _ :< TM.PrimType PT.Rune ->
      return $ BLT.PrimNum $ BPT.Int $ BPT.Explicit IntSize32
    _ :< TM.PrimType (PT.Float size) ->
      return $ BLT.PrimNum $ BPT.Float $ BPT.Explicit size
    _ :< TM.PrimType PT.Pointer ->
      return BLT.Pointer
    _ :< TM.Data _ dataName []
      | S.notMember dataName unwrapped -> do
          unaryFieldTypeOrNone <- lookupUnaryFieldType h m dataName
          case unaryFieldTypeOrNone of
            Just fieldType ->
              getBaseLowTypeUnwrapping h m (S.insert dataName unwrapped) (weakenType fieldType)
            Nothing ->
              raiseNonBaseLowType h m (weakenType t')
    _ :< _ ->
      raiseNonBaseLowType h m (weakenType t')

lookupUnaryFieldType :: Handle -> Hint -> DD.DefiniteDescription -> App (Maybe TM.Type)
lookupUnaryFieldType h m dataName = do
  representation <- liftIO $ OptimizableData.lookup (optDataHandle h) dataName
  case representation of
    Just OD.Unary ->
      Just <$> specializeUnaryDataType h m dataName []
    _ ->
      return Nothing

foreignPrimTypes :: [PT.PrimType]
foreignPrimTypes =
  [PT.Int IntSize32, PT.Int IntSize64, PT.Float FloatSize32, PT.Float FloatSize64, PT.Pointer]

variadicPrimTypes :: [PT.PrimType]
variadicPrimTypes =
  [PT.Int IntSize32, PT.Int IntSize64, PT.Float FloatSize64, PT.Pointer]

getForeignBaseLowType :: Handle -> EN.ExternalName -> [PT.PrimType] -> WT.WeakType -> App BLT.BaseLowType
getForeignBaseLowType h externalName allowedTypes t@(m :< _)
  | EN.isLLVMIntrinsic externalName =
      getBaseLowTypeUnwrapping h m S.empty t
  | otherwise =
      getBoundaryBaseLowType h m allowedTypes t

getBoundaryBaseLowType :: Handle -> Hint -> [PT.PrimType] -> WT.WeakType -> App BLT.BaseLowType
getBoundaryBaseLowType h m allowedTypes t = do
  lowType <- getBaseLowTypeUnwrapping h m S.empty t
  let primType = toPrimType lowType
  if primType `elem` allowedTypes
    then return lowType
    else
      raiseError m $
        "Expected:\n  "
          <> showAlternatives (map PrimType.toText allowedTypes)
          <> "\nFound:\n  "
          <> PrimType.toText primType

toPrimType :: BLT.BaseLowType -> PT.PrimType
toPrimType lowType =
  case lowType of
    BLT.PrimNum primNum ->
      fromBasePrimType primNum
    BLT.Pointer ->
      PT.Pointer

showAlternatives :: [T.Text] -> T.Text
showAlternatives texts =
  case reverse texts of
    lastText : initTexts@(_ : _) ->
      T.intercalate ", " (reverse initTexts) <> ", or " <> lastText
    _ ->
      T.concat texts

getForeignCodType :: Handle -> Hint -> WT.WeakType -> App (FCT.ForeignCodType BLT.BaseLowType)
getForeignCodType h m t = do
  t' <- TypeUtil.reduceWeakType h t
  case t' of
    _ :< WT.Void ->
      return FCT.Void
    _ ->
      FCT.Cod <$> getBoundaryBaseLowType h m foreignPrimTypes t'

ensureExposableName :: Handle -> Hint -> EN.ExternalName -> App ()
ensureExposableName h m extName = do
  let entrySymbol = Arch.entrySymbol $ Platform.getArch $ Global.platformHandle (globalHandle h)
  when (EN.reify extName == entrySymbol) $
    raiseError m $
      "`" <> EN.reify extName <> "` is the entry point of the target and cannot be exposed"
  when (EN.isLLVMIntrinsic extName) $
    raiseError m $
      "`" <> EN.reify extName <> "` is reserved for LLVM intrinsics and cannot be exposed"

getExposedSignature :: Handle -> Hint -> DD.DefiniteDescription -> App F.FunctionSignature
getExposedSignature h m dd = do
  t <- Type.lookupOrCritical (typeHandle h) m dd
  case t of
    _ :< WT.Pi piKind _ impParams expParams defaultParams cod -> do
      unless (null impParams) $
        raiseError m "An exposed function cannot have implicit parameters"
      unless (null defaultParams) $
        raiseError m "An exposed function cannot have default parameters"
      when (any (VK.isSource . getBinderKind) expParams) $
        raiseError m "An exposed function cannot have source-passing parameters"
      case piKind of
        PK.DestinationPassing _ ->
          raiseError m "An exposed function cannot be destination-passing"
        _ ->
          return ()
      domList <- mapM (\(_, _, _, domType) -> getBoundaryBaseLowType h m foreignPrimTypes domType) expParams
      cod' <- getForeignCodType h m cod
      return (domList, cod')
    _ ->
      raiseCritical m $ "The type of `" <> DD.reify dd <> "` is not a function type"

getIntLiteralSize :: Handle -> Hint -> Integer -> WT.WeakType -> App (IntSize, TM.Type)
getIntLiteralSize h m =
  getIntLiteralSizeUnwrapping h m S.empty

getIntLiteralSizeUnwrapping :: Handle -> Hint -> UnwrappedTypes -> Integer -> WT.WeakType -> App (IntSize, TM.Type)
getIntLiteralSizeUnwrapping h m unwrapped x t = do
  t' <- TypeUtil.reduceWeakType h t >>= elaborateType h
  case t' of
    _ :< TM.PrimType (PT.Int size) ->
      return (size, t')
    _ :< TM.Data _ dataName []
      | S.notMember dataName unwrapped -> do
          unaryFieldTypeOrNone <- lookupUnaryFieldType h m dataName
          case unaryFieldTypeOrNone of
            Just fieldType ->
              getIntLiteralSizeUnwrapping h m (S.insert dataName unwrapped) x (weakenType fieldType)
            Nothing ->
              raiseNonIntType h m x (weakenType t')
    _ :< _ ->
      raiseNonIntType h m x (weakenType t')

getFloatLiteralSize :: Handle -> Hint -> ExactFloat -> WT.WeakType -> App (FloatSize, TM.Type)
getFloatLiteralSize h m =
  getFloatLiteralSizeUnwrapping h m S.empty

getFloatLiteralSizeUnwrapping :: Handle -> Hint -> UnwrappedTypes -> ExactFloat -> WT.WeakType -> App (FloatSize, TM.Type)
getFloatLiteralSizeUnwrapping h m unwrapped x t = do
  t' <- TypeUtil.reduceWeakType h t >>= elaborateType h
  case t' of
    _ :< TM.PrimType (PT.Float size) ->
      return (size, t')
    _ :< TM.Data _ dataName []
      | S.notMember dataName unwrapped -> do
          unaryFieldTypeOrNone <- lookupUnaryFieldType h m dataName
          case unaryFieldTypeOrNone of
            Just fieldType ->
              getFloatLiteralSizeUnwrapping h m (S.insert dataName unwrapped) x (weakenType fieldType)
            Nothing ->
              raiseNonFloatType h m x (weakenType t')
    _ :< _ ->
      raiseNonFloatType h m x (weakenType t')

elaborateStringLiteral :: Handle -> Hint -> MID.ModuleID -> BS.ByteString -> WT.WeakType -> App (PV.PrimValue TM.Type)
elaborateStringLiteral h m coreModuleID bytes t = do
  let stringDD = makeCoreStringDD coreModuleID
  let binaryDD = makeCoreBinaryDD coreModuleID
  t' <- TypeUtil.reduceWeakType h t >>= elaborateType h
  case t' of
    _ :< TM.PrimType PT.Text -> do
      text <- decodeStringLiteralBytes m bytes
      return $ PV.Text text
    _ :< TM.PrimType PT.Blob -> do
      return $ PV.Blob bytes
    _ :< TM.BoxNoema inner -> do
      inner' <- TypeUtil.reduceWeakType h (weakenType inner) >>= elaborateType h
      if isStringObjectType stringDD inner'
        then do
          text <- decodeStringLiteralBytes m bytes
          return $ PV.NoeticString inner' text
        else
          if isBinaryObjectType binaryDD inner'
            then return $ PV.NoeticBinary inner bytes
            else raiseNonStringType h m bytes (weakenType t')
    _ :< _ ->
      raiseNonStringType h m bytes (weakenType t')

decodeStringLiteralBytes :: Hint -> BS.ByteString -> App T.Text
decodeStringLiteralBytes m bytes = do
  case decodeUtf8Bytes bytes of
    Right text ->
      return text
    Left reason ->
      raiseError m $ "This string literal is not valid UTF-8.\nReason: " <> reason

isStringObjectType :: DD.DefiniteDescription -> TM.Type -> Bool
isStringObjectType stringDD t =
  case t of
    _ :< TM.Data _ dd [] ->
      dd == stringDD
    _ ->
      False

isBinaryObjectType :: DD.DefiniteDescription -> TM.Type -> Bool
isBinaryObjectType binaryDD t =
  case t of
    _ :< TM.Resource dd _ ->
      dd == binaryDD
    _ ->
      False

makeCoreStringDD :: MID.ModuleID -> DD.DefiniteDescription
makeCoreStringDD moduleID = do
  let stringSGL = SGL.new moduleID SL.stringLocator
  DD.newByGlobalLocator stringSGL BN.stringType

makeCoreBinaryDD :: MID.ModuleID -> DD.DefiniteDescription
makeCoreBinaryDD moduleID = do
  let binarySGL = SGL.new moduleID SL.binaryLocator
  DD.newByGlobalLocator binarySGL BN.binary

elaborateWeakBinder :: Handle -> BinderF WT.WeakType -> App (BinderF TM.Type)
elaborateWeakBinder h (m, k, x, t) = do
  t' <- elaborateType h t
  return (m, k, x, t')

elaborateLet :: Handle -> (BinderF WT.WeakType, WT.WeakTerm) -> App (BinderF TM.Type, TM.Term)
elaborateLet h (xt, e) = do
  xt' <- elaborateWeakBinder h xt
  e' <- elaborate' h e
  return (xt', e')

elaborateLamAttr :: Handle -> Hint -> AttrL.AttrF AS.AttrSpec WT.WeakType -> App (AttrL.Attr TM.Type)
elaborateLamAttr h m (AttrL.Attr {lamKind, typeAttrs, identity}) = do
  lamKind' <- traverse (elaborateType h) lamKind
  typeAttrs' <- elaborateAttrSpec h m typeAttrs
  return $ AttrL.Attr {lamKind = lamKind', typeAttrs = typeAttrs', identity}

elaborateAttrSpec :: Handle -> Hint -> AS.AttrSpec -> App (S.Set VK.TypeAttr)
elaborateAttrSpec h m spec = do
  spec' <- liftIO $ Hole.resolveAttrSpec (holeHandle h) spec
  case spec' of
    AS.Declared attrs ->
      return attrs
    AS.Inferred _ ->
      raiseError m "Could not infer the attributes here"

type ClauseContext =
  [(Ident, (Maybe DD.DefiniteDescription, IsConstLike, [Ident]))]

data PatternTree
  = Leaf
  | Node (Maybe T.Text) IsConstLike [(Ident, PatternTree)]
  deriving (Show)

patternTreeToText :: (Ident, PatternTree) -> T.Text
patternTreeToText (x, t) =
  case t of
    Leaf ->
      Ident.toText x
    Node mFunc isConstLike args -> do
      case mFunc of
        Nothing -> do
          T.intercalate ", " (map patternTreeToText args)
        Just func ->
          if isConstLike
            then func
            else func <> "(" <> T.intercalate ", " (map patternTreeToText args) <> ")"

suppress :: (Ident, PatternTree) -> (Ident, PatternTree)
suppress (x, tree) = do
  case tree of
    Leaf ->
      (suppress' x, Leaf)
    Node dd isConstLike args -> do
      (suppress' x, Node dd isConstLike (map suppress args))

suppress' :: Ident -> Ident
suppress' (I (_, i)) =
  I (holeLiteral, i)

makeTree :: Hint -> ClauseContext -> App (Ident, PatternTree)
makeTree m ctx =
  case ctx of
    [] ->
      raiseCritical m "Kernel.Elaborate.Elaborate.makeTree: invalid argument (empty context)"
    [(v, (mDD, isConstLike, args))] ->
      return (v, Node (DD.localLocator <$> mDD) isConstLike (map (,Leaf) args))
    (v, (dd, isConstLike, args)) : rest -> do
      (v', t) <- makeTree m rest
      return (v', graft v (Node (DD.localLocator <$> dd) isConstLike (map (,Leaf) args)) t)

graft :: Ident -> PatternTree -> PatternTree -> PatternTree
graft from to tree =
  case tree of
    Leaf ->
      Leaf
    Node dd isConstLike children -> do
      Node dd isConstLike $ flip map children $ \(x, t) -> do
        if x == from
          then (x, to)
          else (x, graft from to t)

holeIdent :: Ident
holeIdent =
  I (holeLiteral, 0)

elaborateDecisionTree ::
  Handle ->
  ClauseContext ->
  Hint ->
  Hint ->
  DT.DecisionTree WT.WeakType WT.WeakTerm ->
  App (DT.DecisionTree TM.Type TM.Term)
elaborateDecisionTree h ctx mOrig m tree =
  case tree of
    DT.Leaf xs letSeq body -> do
      letSeq' <- mapM (bimapM (elaborateWeakBinder h) (elaborate' h)) letSeq
      body' <- elaborate' h body
      return $ DT.Leaf xs letSeq' body'
    DT.Unreachable ->
      return DT.Unreachable
    DT.Switch (cursor, cursorType) (fallbackClause, clauseList) -> do
      cursorType' <- TypeUtil.reduceWeakType h cursorType >>= elaborateType h
      switchSpec <- getSwitchSpecForCaseList h m cursorType' clauseList
      case switchSpec of
        LiteralSwitch -> do
          when (DT.isUnreachable fallbackClause) $ do
            raiseLiteralNonExhaustivePatternMatching m
          fallbackClause' <- elaborateDecisionTree h ctx mOrig m fallbackClause
          clauseList' <- mapM (elaborateClause h mOrig cursor cursorType' ctx) clauseList
          ensureDistinctIntegerLiteralValues cursorType' $ zip clauseList clauseList'
          return $ DT.Switch (cursor, cursorType') (fallbackClause', clauseList')
        ConsSwitch consList -> do
          let activeConsList = DT.getConstructors clauseList
          let diff = S.difference (S.fromList consList) (S.fromList activeConsList)
          if S.size diff == 0
            then do
              clauseList' <- mapM (elaborateClause h mOrig cursor cursorType' ctx) clauseList
              return $ DT.Switch (cursor, cursorType') (DT.Unreachable, clauseList')
            else do
              case fallbackClause of
                DT.Unreachable -> do
                  (rootIdent, tBase) <- makeTree mOrig ctx
                  uncoveredPatterns <- forM (S.toList diff) $ \(consDD, isConstLike) -> do
                    (_, keys, _) <- ParamKey.lookupOrError (paramKeyHandle h) m consDD
                    let expArity = length keys
                    let args = map (const (holeIdent, Node (Just holeLiteral) True [])) [1 .. expArity]
                    let tBase' = graft cursor (Node (Just $ DD.localLocator consDD) isConstLike args) tBase
                    return $ patternTreeToText $ suppress (rootIdent, tBase')
                  let uncoveredPatterns' = T.concat $ flip map uncoveredPatterns $ \ex -> do
                        "| " <> ex <> " => ...\n"
                  raiseError mOrig $
                    "This pattern matching does not cover the following:\n" <> uncoveredPatterns'
                _ -> do
                  fallbackClause' <- elaborateDecisionTree h ctx mOrig m fallbackClause
                  clauseList' <- mapM (elaborateClause h mOrig cursor cursorType' ctx) clauseList
                  return $ DT.Switch (cursor, cursorType') (fallbackClause', clauseList')

elaborateClause ::
  Handle ->
  Hint ->
  Ident ->
  TM.Type ->
  ClauseContext ->
  DT.Case WT.WeakType WT.WeakTerm ->
  App (DT.Case TM.Type TM.Term)
elaborateClause h mOrig cursor cursorType ctx decisionCase = do
  case decisionCase of
    DT.LiteralCase mPat literal cont -> do
      literal' <- normalizeLiteralPattern h mPat cursorType literal
      cont' <- elaborateDecisionTree h ctx mOrig mPat cont
      return $ DT.LiteralCase mPat literal' cont'
    DT.ConsCase record@DT.ConsCaseRecord {..} -> do
      let (dataTerms, dataTypes) = unzip dataArgs
      dataTerms' <- mapM (elaborateType h) dataTerms
      dataTypes' <- mapM (elaborateType h) dataTypes
      consImpBinders' <- mapM (elaborateWeakBinder h) consImpBinders
      consBinders' <- mapM (elaborateWeakBinder h) consBinders
      let consBinderIdents = map getBinderIdent consBinders
      let consContext = (cursor, (Just consDD, isConstLike, consBinderIdents))
      cont' <- elaborateDecisionTree h (consContext : ctx) mOrig mCons cont
      return $
        DT.ConsCase
          record
            { DT.dataArgs = zip dataTerms' dataTypes',
              DT.consImpBinders = consImpBinders',
              DT.consBinders = consBinders',
              DT.cont = cont'
            }

raiseNonBaseLowType :: Handle -> Hint -> WT.WeakType -> App a
raiseNonBaseLowType h m t = do
  typeText <- liftIO $ showTypeInMessage h t
  raiseError m $
    "Expected:\n  an integer, a float, or a pointer\nFound:\n  "
      <> typeText

ensureDistinctIntegerLiteralValues :: TM.Type -> [(DT.Case WT.WeakType WT.WeakTerm, DT.Case TM.Type TM.Term)] -> App ()
ensureDistinctIntegerLiteralValues cursorType clausePairs = do
  let integerPairs = [(mPat, written, value) | (DT.LiteralCase mPat (LI.Int written) _, DT.LiteralCase _ (LI.Int value) _) <- clausePairs]
  let go seen pairs =
        case pairs of
          [] ->
            return ()
          (mPat, written, value) : rest ->
            case lookup value seen of
              Just earlier ->
                raiseError mPat $
                  "The literal `"
                    <> T.pack (show written)
                    <> "` is the same value as the literal `"
                    <> T.pack (show earlier)
                    <> "` at the type "
                    <> toTextType (weakenType cursorType)
              Nothing ->
                go ((value, written) : seen) rest
  go [] integerPairs

normalizeLiteralPattern :: Handle -> Hint -> TM.Type -> LI.Literal -> App LI.Literal
normalizeLiteralPattern h m cursorType literal =
  case literal of
    LI.Rune _ ->
      return literal
    LI.Int i -> do
      cursorType' <- inlineType h m cursorType
      case cursorType' of
        _ :< TM.PrimType (PT.Int size) ->
          return $ LI.Int $ Wrap.unsignedOf size i
        _ ->
          raiseError m $
            "An integer pattern cannot be used against "
              <> toTextType (weakenType cursorType')
              <> "."

raiseNonIntType :: Handle -> Hint -> Integer -> WT.WeakType -> App a
raiseNonIntType h m x t = do
  typeText <- liftIO $ showTypeInMessage h t
  raiseError m $
    "The term `"
      <> T.pack (show x)
      <> "` is an integer, but its type is: "
      <> typeText

raiseNonFloatType :: Handle -> Hint -> ExactFloat -> WT.WeakType -> App a
raiseNonFloatType h m x t = do
  typeText <- liftIO $ showTypeInMessage h t
  raiseError m $
    "The term `"
      <> T.pack (showExactFloat x)
      <> "` is a float, but its type is: "
      <> typeText

raiseNonStringType :: Handle -> Hint -> BS.ByteString -> WT.WeakType -> App a
raiseNonStringType h m bytes t = do
  typeText <- liftIO $ showTypeInMessage h t
  raiseError m $
    "The term `"
      <> T.pack (show bytes)
      <> "` is a string literal, but its type is neither text, blob, &string, nor &binary: "
      <> typeText

raiseLiteralNonExhaustivePatternMatching :: Hint -> App a
raiseLiteralNonExhaustivePatternMatching m =
  raiseError m "Pattern matching on literals must have a fallback clause"

raiseEmptyNonExhaustivePatternMatching :: Hint -> App a
raiseEmptyNonExhaustivePatternMatching m =
  raiseError m "Empty pattern matching can only be performed on empty ADT values"

data SwitchSpec
  = LiteralSwitch
  | ConsSwitch [(DD.DefiniteDescription, IsConstLike)]

getSwitchSpec :: Handle -> Hint -> TM.Type -> App SwitchSpec
getSwitchSpec h m cursorType = do
  case cursorType of
    _ :< TM.Data _ dataName _ -> do
      consInfoList <- DI.consInfoList <$> Data.lookupOrCritical (dataHandle h) m dataName
      return $ ConsSwitch $ map (\consInfo -> (DI.consName consInfo, DI.isConstLike consInfo)) consInfoList
    _ :< TM.PrimType (PT.Int _) -> do
      return LiteralSwitch
    _ :< TM.PrimType PT.Rune -> do
      return LiteralSwitch
    _ ->
      raiseError m $
        "This term is expected to be an ADT value or a literal, but found:\n"
          <> toTextType (weakenType cursorType)

getSwitchSpecForCaseList :: Handle -> Hint -> TM.Type -> [DT.Case t a] -> App SwitchSpec
getSwitchSpecForCaseList h m cursorType caseList =
  if any DT.isLiteralCase caseList
    then return LiteralSwitch
    else getSwitchSpec h m cursorType

fillHole ::
  Handle ->
  Hint ->
  HID.HoleID ->
  [WT.WeakType] ->
  App WT.WeakType
fillHole h m holeID es = do
  holeSubst <- liftIO $ Hole.getTypeSubst (holeHandle h)
  case THS.lookup holeID holeSubst of
    Nothing ->
      raiseError m "Could not infer the type here"
    Just (xs, e)
      | length xs == length es -> do
          e' <- chaseHole h m e
          liftIO $ Hole.insertTypeSubst (holeHandle h) holeID xs e'
          let s = Subst.makeTypeSubst xs es
          liftIO $ Subst.substType (substHandle h) s e'
      | otherwise ->
          raiseError m "Arity mismatch"

chaseHole :: Handle -> Hint -> WT.WeakType -> App WT.WeakType
chaseHole h m t =
  case t of
    _ :< WT.TypeHole holeID es ->
      fillHole h m holeID es
    _ ->
      return t

stmtKindToDefKind :: SK.StmtKindTerm a -> [(binder, b)] -> Maybe Definition.DefKind
stmtKindToDefKind stmtKind defaultParams =
  case stmtKind of
    SK.Inline ->
      Just Definition.Inline
    SK.Constant ->
      Just Definition.Inline
    SK.Template ->
      Just Definition.Template
    SK.DefineMeta ->
      Just Definition.DefineMeta
    SK.DataIntro {} ->
      Just Definition.DataIntro
    _ ->
      if null defaultParams
        then Nothing
        else Just Definition.Define

prepareDefinitionTrace ::
  TermTrace.Handle ->
  Maybe Definition.DefKind ->
  TM.Term ->
  [(BinderF TM.Type, TM.Term)] ->
  IO (TM.Term, [(BinderF TM.Type, TM.Term)], IntSet.IntSet)
prepareDefinitionTrace traceHandle mDefKind body defaultParams = do
  (body', bodySiteIDs) <- prepareTermTrace traceHandle mDefKind body
  defaultResults <- forM defaultParams $ \(binder, value) -> do
    (value', siteIDs) <- prepareTermTrace traceHandle mDefKind value
    return ((binder, value'), siteIDs)
  return (body', map fst defaultResults, IntSet.unions $ bodySiteIDs : map snd defaultResults)

prepareTermTrace :: TermTrace.Handle -> Maybe Definition.DefKind -> TM.Term -> IO (TM.Term, IntSet.IntSet)
prepareTermTrace traceHandle mDefKind term = do
  case mDefKind of
    Just Definition.Inline ->
      return (term, TraceSites.traceIDSet term)
    Just Definition.Template ->
      TraceSites.annotate traceHandle term
    Just Definition.DefineMeta ->
      TraceSites.annotate traceHandle term
    Just Definition.DataIntro ->
      return (term, TraceSites.traceIDSet term)
    Just Definition.Define ->
      return (term, IntSet.empty)
    Nothing ->
      return (term, IntSet.empty)

shouldTraceDefinition :: Maybe Definition.DefKind -> Bool
shouldTraceDefinition mDefKind = do
  case mDefKind of
    Just Definition.Inline ->
      True
    Just Definition.Template ->
      False
    Just Definition.DefineMeta ->
      True
    Just Definition.DataIntro ->
      True
    Just Definition.Define ->
      False
    Nothing ->
      False

getWeakTypeEnv :: Handle -> IO WeakType.WeakTypeEnv
getWeakTypeEnv h =
  WeakType.get $ weakTypeHandle h
