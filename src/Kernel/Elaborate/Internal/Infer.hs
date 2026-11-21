{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Use list comprehension" #-}

module Kernel.Elaborate.Internal.Infer
  ( Handle,
    inferStmt,
  )
where

import App.App (App)
import App.Run (raiseCritical, raiseError)
import Control.Comonad.Cofree
import Control.Monad
import Control.Monad.IO.Class (MonadIO (liftIO))
import Data.HashMap.Strict qualified as Map
import Data.IORef
import Data.IntMap qualified as IntMap
import Data.Set qualified as S
import Data.Text qualified as T
import Gensym.Gensym qualified as Gensym
import Kernel.Common.CreateGlobalHandle qualified as Global
import Kernel.Common.Handle.Global.ModulePath qualified as ModulePath
import Kernel.Common.Handle.Global.ParamKey qualified as ParamKey
import Kernel.Common.Handle.Global.Type qualified as Type
import Kernel.Elaborate.Internal.Handle.Constraint qualified as Constraint
import Kernel.Elaborate.Internal.Handle.Elaborate
import Kernel.Elaborate.Internal.Handle.Hole qualified as Hole
import Kernel.Elaborate.Internal.Handle.WeakDecl qualified as WeakDecl
import Kernel.Elaborate.Internal.Handle.WeakType qualified as WeakType
import Kernel.Elaborate.Internal.Handle.WeakTypeDef qualified as WeakTypeDef
import Kernel.Elaborate.Internal.TypeMessage (showTypeInMessage)
import Kernel.Elaborate.Internal.Unify qualified as Unify
import Kernel.Elaborate.TypeHoleSubst qualified as THS
import Language.Common.Annotation qualified as Annotation
import Language.Common.Arity qualified as Arity
import Language.Common.Attr.Data qualified as AttrD
import Language.Common.Attr.DataIntro qualified as AttrDI
import Language.Common.Attr.Lam qualified as AttrL
import Language.Common.Attr.VarGlobal qualified as AttrVG
import Language.Common.BaseName qualified as BN
import Language.Common.Binder
import Language.Common.CallConv qualified as CC
import Language.Common.CallConvSpec qualified as CCS
import Language.Common.CallSite (IsDestCall, IsSourceArg)
import Language.Common.CodeVariant qualified as CV
import Language.Common.CreateSymbol qualified as Gensym
import Language.Common.DataInfo qualified as DI
import Language.Common.DecisionTree qualified as DT
import Language.Common.DefaultArgs qualified as DefaultArgs
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.ExternalName qualified as EN
import Language.Common.Foreign qualified as F
import Language.Common.ForeignCodType qualified as FCT
import Language.Common.Geist qualified as G
import Language.Common.HoleID qualified as HID
import Language.Common.Ident (Ident, isHole)
import Language.Common.Ident.Reify qualified as Ident
import Language.Common.ImpArgs qualified as ImpArgs
import Language.Common.LamKind qualified as LK
import Language.Common.Literal qualified as L
import Language.Common.LocalDefKind qualified as LDK
import Language.Common.LowMagic qualified as LM
import Language.Common.Magic qualified as M
import Language.Common.ModuleID qualified as MID
import Language.Common.NominalTag (NominalTag)
import Language.Common.PiKind qualified as PK
import Language.Common.PrimOp
import Language.Common.PrimType qualified as PT
import Language.Common.SourceLocator qualified as SL
import Language.Common.StmtKind qualified as SK
import Language.Common.StrictGlobalLocator qualified as SGL
import Language.Common.VarKind qualified as VK
import Language.LowComp.DeclarationName qualified as DN
import Language.WeakTerm.CreateHole qualified as WT
import Language.WeakTerm.Subst qualified as Subst
import Language.WeakTerm.WeakPrimValue qualified as WPV
import Language.WeakTerm.WeakStmt
import Language.WeakTerm.WeakTerm qualified as WT
import Logger.Hint

type BoundVarEnv = [BinderF WT.WeakType]

inferStmt :: Handle -> WeakStmt -> App WeakStmt
inferStmt h stmt =
  case stmt of
    WeakStmtDefineTerm isConstLike stmtKind m x impParams expParams defaultParams codType e -> do
      (impParams', h') <- inferImpBinder h impParams
      (expParams', h'') <- inferBinder' h' expParams
      (defaultParams', h''') <- inferImpBinderWithDefaults h'' defaultParams
      let defaultParamBinders = map fst defaultParams'
      codType' <- inferType h''' codType
      case stmtKind of
        SK.Macro -> do
          unless (null defaultParams') $ do
            raiseError m "`define-meta` cannot have default parameters"
          forM_ (expParams' ++ map fst defaultParams') $ \(mx, _, _, t) ->
            checkIsCodeType h''' mx t
          checkIsCodeType h''' m codType'
        SK.ConstantMeta -> do
          checkIsCodeType h''' m codType'
        _ ->
          return ()
      when (SK.isDestPassingStmtKind stmtKind) $ do
        require h VK.Sized Destination m codType'
      liftIO $ insertType h''' x $ m :< WT.Pi (PK.fromStmtKind stmtKind isConstLike) impParams' expParams' defaultParamBinders codType'
      stmtKind' <- inferStmtKindTerm h''' stmtKind
      e' <- check (h''' {currentDefinition = Just x}) e codType'
      case getMainUnitType stmtKind of
        Just unitType -> do
          let expected = m :< WT.Pi PK.normal [] [] [] unitType
          let actual = m :< WT.Pi PK.normal impParams' expParams' defaultParamBinders codType'
          liftIO $ Constraint.insert (constraintHandle h''') expected actual
        Nothing ->
          return ()
      return $ WeakStmtDefineTerm isConstLike stmtKind' m x impParams' expParams' defaultParams' codType' e'
    WeakStmtDefineType isConstLike stmtKind m x impParams expParams defaultParams codType body -> do
      (impParams', h') <- inferImpBinder h impParams
      (expParams', h'') <- inferBinder' h' expParams
      (defaultParams', h''') <- inferImpBinderWithDefaults h'' defaultParams
      let defaultParamBinders = map fst defaultParams'
      codType' <- inferType h''' codType
      liftIO $ insertType h''' x $ m :< WT.Pi (PK.Normal isConstLike) impParams' expParams' defaultParamBinders codType'
      body' <- inferType h''' body
      stmtKind' <- inferStmtKindType h''' stmtKind
      return $ WeakStmtDefineType isConstLike stmtKind' m x impParams' expParams' defaultParams' codType' body'
    WeakStmtDefineResource m isActual dd resourceID unitType discarder copier resourceSize -> do
      unitType' <- inferType h unitType
      (discarderType, copierType) <- liftIO $ makeResourceHandlerTypes h m unitType'
      discarder' <- check h discarder discarderType
      copier' <- check h copier copierType
      resourceSize' <- check h resourceSize (WT.intType m)
      let piType = m :< WT.Pi (PK.Normal True) [] [] [] (m :< WT.Tau)
      liftIO $ insertType h dd piType
      return $ WeakStmtDefineResource m isActual dd resourceID unitType' discarder' copier' resourceSize'
    WeakStmtTrope m name defineMetaList -> do
      defineMetaList' <- mapM (inferDefineMeta h) defineMetaList
      return $ WeakStmtTrope m name defineMetaList'
    WeakStmtVariadic kind m dd -> do
      return $ WeakStmtVariadic kind m dd
    WeakStmtNominal m geistList -> do
      geistList' <- forM geistList $ \(tag, geist) -> do
        geist' <- inferGeist h tag geist
        return (tag, geist')
      return $ WeakStmtNominal m geistList'
    WeakStmtForeign foreignList ->
      return $ WeakStmtForeign foreignList
    WeakStmtExpose exportList ->
      return $ WeakStmtExpose exportList
    WeakStmtNamespace m dd ->
      return $ WeakStmtNamespace m dd

inferDefineMeta :: Handle -> WeakDefineMeta -> App WeakDefineMeta
inferDefineMeta h defineMeta = do
  let m = weakDefineMetaLoc defineMeta
  targetArgsWithKinds <- mapM (inferTypeWithKind h) $ weakDefineMetaTargetArgs defineMeta
  let targetArgs' = map fst targetArgsWithKinds
  targetType <- Type.lookup' (typeHandle h) m (weakDefineMetaTarget defineMeta)
  targetType' <- resolveType h targetType
  (expectedExpParams, expectedCod) <-
    case targetType' of
      _ :< WT.Pi _ impParams expParams defaultParams cod -> do
        unless (null defaultParams) $ do
          raiseError m "The target of a `define-meta` in a `trope` cannot have default parameters"
        let targetVar = m :< WT.VarGlobal (AttrVG.new Arity.zero) (weakDefineMetaTarget defineMeta)
        ensureImplicitArityCorrectness h targetVar (length impParams) (length targetArgs')
        subType <- inferArgsTypes h IntMap.empty m targetArgsWithKinds impParams
        requireAttrsForInstantiation h m impParams targetArgs'
        expParams' <- substTermBinders h subType expParams
        cod' <- liftIO $ Subst.substType (substHandle h) subType cod
        return (expParams', cod')
      _ -> do
        typeText <- liftIO $ showTypeInMessage h targetType'
        raiseError m $ "Expected a `define-meta` target, but got: " <> typeText
  (expParams', h') <- inferBinder' h $ weakDefineMetaExpParams defineMeta
  cod' <- inferType h' $ weakDefineMetaCod defineMeta
  let expectedHelperType = m :< WT.Pi PK.normal [] expectedExpParams [] expectedCod
  let actualHelperType = m :< WT.Pi PK.normal [] expParams' [] cod'
  liftIO $ Constraint.insert (constraintHandle h') expectedHelperType actualHelperType
  body' <- check h' (weakDefineMetaBody defineMeta) cod'
  return
    defineMeta
      { weakDefineMetaTargetArgs = targetArgs',
        weakDefineMetaExpParams = expParams',
        weakDefineMetaCod = cod',
        weakDefineMetaBody = body'
      }

inferGeist :: Handle -> NominalTag -> G.Geist WT.WeakType WT.WeakTerm -> App (G.Geist WT.WeakType WT.WeakTerm)
inferGeist h tag (G.Geist {..}) = do
  (impParams', h') <- inferImpBinder h impParams
  (expParams', h'') <- inferBinder' h' expParams
  (defaultParams', h''') <- inferImpBinderWithDefaults h'' defaultParams
  let defaultParamBinders = map fst defaultParams'
  cod' <- inferType h''' cod
  let kind = PK.fromNominalTag tag isConstLike
  requireSizedForDestination h kind loc cod'
  liftIO $ insertType h''' name $ loc :< WT.Pi kind impParams' expParams' defaultParamBinders cod'
  return $ G.Geist {impParams = impParams', defaultParams = defaultParams', expParams = expParams', cod = cod', ..}

insertType :: Handle -> DD.DefiniteDescription -> WT.WeakType -> IO ()
insertType h dd t = do
  typeOrNone <- Type.lookupMaybe' (typeHandle h) dd
  case typeOrNone of
    Nothing ->
      return ()
    Just declaredType -> do
      Constraint.insert (constraintHandle h) declaredType t
  Type.insert' (typeHandle h) dd t

inferStmtKindTerm :: Handle -> SK.StmtKindTerm WT.WeakType -> App (SK.StmtKindTerm WT.WeakType)
inferStmtKindTerm h stmtKind =
  case stmtKind of
    SK.Define ->
      return SK.Define
    SK.DestPassing ->
      return SK.DestPassing
    SK.DestPassingInline ->
      return SK.DestPassingInline
    SK.Inline ->
      return SK.Inline
    SK.Constant ->
      return SK.Constant
    SK.ConstantMeta ->
      return SK.ConstantMeta
    SK.Macro ->
      return SK.Macro
    SK.MacroInline ->
      return SK.MacroInline
    SK.Main t -> do
      t' <- inferType h t
      return $ SK.Main t'
    SK.DataIntro consName dataParams consImpParams expConsParams discriminant -> do
      (dataParams', h') <- inferBinder' h dataParams
      (consImpParams', h'') <- inferImpBinder h' consImpParams
      (expConsParams', _) <- inferBinder' h'' expConsParams
      return $ SK.DataIntro consName dataParams' consImpParams' expConsParams' discriminant

inferStmtKindType :: Handle -> SK.StmtKindType WT.WeakType -> App (SK.StmtKindType WT.WeakType)
inferStmtKindType h stmtKind =
  case stmtKind of
    SK.Alias ->
      return SK.Alias
    SK.Data dataName dataParams consInfoList isNominal -> do
      (dataParams', h') <- inferBinder' h dataParams
      consInfoList' <- forM consInfoList $ \(savedHint, consInfo) -> do
        (consImpParams', h'') <- inferImpBinder h' (DI.consImpParams consInfo)
        (consParams', _) <- inferBinder' h'' (DI.consParams consInfo)
        return (savedHint, consInfo {DI.consImpParams = consImpParams', DI.consParams = consParams'})
      return $ SK.Data dataName dataParams' consInfoList' isNominal

makeWeakCoreType ::
  Hint ->
  MID.ModuleID ->
  SL.SourceLocator ->
  BN.BaseName ->
  Arity.Arity ->
  [WT.WeakType] ->
  WT.WeakType
makeWeakCoreType m moduleID sourceLocator baseName arity args = do
  let sgl = SGL.new moduleID sourceLocator
  let typeName = DD.newByGlobalLocator sgl baseName
  let attr = AttrVG.Attr {arity, isConstLike = False, isDestPassing = False}
  let typeVar = m :< WT.TVarGlobal attr typeName
  m :< WT.TyApp typeVar args

makeWeakListType :: Hint -> MID.ModuleID -> WT.WeakType -> WT.WeakType
makeWeakListType m moduleID elemType =
  makeWeakCoreType m moduleID SL.listLocator BN.list (Arity.fromInt 1) [elemType]

makeWeakPairType :: Hint -> MID.ModuleID -> WT.WeakType -> WT.WeakType -> WT.WeakType
makeWeakPairType m moduleID leftType rightType =
  makeWeakCoreType m moduleID SL.pairLocator BN.pairType (Arity.fromInt 2) [leftType, rightType]

makeWeakCodeVariableType :: Hint -> MID.ModuleID -> WT.WeakType
makeWeakCodeVariableType m moduleID = do
  let codeVariableTypeDD = DD.newByGlobalLocator (SGL.new moduleID SL.codeLocator) BN.codeVariableType
  m :< WT.TyApp (m :< WT.TVarGlobal AttrVG.constLike codeVariableTypeDD) []

getMainUnitType :: SK.StmtKindTerm WT.WeakType -> Maybe WT.WeakType
getMainUnitType stmtKind =
  case stmtKind of
    SK.Main unitType ->
      return unitType
    _ ->
      Nothing

makeResourceHandlerTypes :: Handle -> Hint -> WT.WeakType -> IO (WT.WeakType, WT.WeakType)
makeResourceHandlerTypes h m unitType = do
  valueForDiscard <- Gensym.newIdentForHole (gensymHandle h)
  shouldRelease <- Gensym.newIdentForHole (gensymHandle h)
  valueForCopy <- Gensym.newIdentForHole (gensymHandle h)
  dest <- Gensym.newIdentForHole (gensymHandle h)
  let intType = WT.intType m
  let pointerType = m :< WT.PrimType PT.Pointer
  let discardParams =
        [ (m, VK.normal, valueForDiscard, pointerType),
          (m, VK.normal, shouldRelease, intType)
        ]
  let copyParams =
        [ (m, VK.normal, valueForCopy, pointerType),
          (m, VK.normal, dest, pointerType)
        ]
  let discarderType = m :< WT.Pi PK.normal [] discardParams [] unitType
  let copierType = m :< WT.Pi PK.normal [] copyParams [] pointerType
  return (discarderType, copierType)

extendHandle :: BinderF WT.WeakType -> Handle -> Handle
extendHandle (mx, k, x, t) h =
  if isHole x then h else h {varEnv = (mx, k, x, t) : varEnv h}

infer :: Handle -> WT.WeakTerm -> App (WT.WeakTerm, WT.WeakType)
infer h term =
  case term of
    m :< WT.Var x -> do
      _ :< t <- WeakType.lookup (weakTypeHandle h) m x
      return (term, m :< t)
    m :< WT.VarGlobal _ name -> do
      _ :< t <- Type.lookup' (typeHandle h) m name
      return (term, m :< t)
    m :< WT.PiIntro attr impParams expParams defaultParams e ->
      inferPiIntro h m Nothing attr impParams expParams defaultParams e
    m :< WT.PiElim spec e impArgs expArgs defaultArgs ->
      inferApplication h m Nothing spec e impArgs expArgs defaultArgs
    m :< WT.PiElimExact e -> do
      lam <- expandPiElimExact h m e
      infer h lam
    m :< WT.DataIntro attr@(AttrDI.Attr {..}) consName dataArgs consImpArgs consArgs -> do
      (dataArgs', _) <- mapAndUnzipM (inferTypeWithKind h) dataArgs
      (consImpArgs', _) <- mapAndUnzipM (inferTypeWithKind h) consImpArgs
      (consArgs', _) <- mapAndUnzipM (infer h) consArgs
      let dataType = m :< WT.Data (AttrD.Attr {isConstLike}) dataName dataArgs'
      return (m :< WT.DataIntro attr consName dataArgs' consImpArgs' consArgs', dataType)
    m :< WT.DataElim {} -> do
      answerType <- liftIO $ newTypeHole h m (varEnv h)
      term' <- check h term answerType
      return (term', answerType)
    m :< WT.BoxIntro letSeq e -> do
      letSeq' <- inferQuoteSeq h letSeq FromNoema
      (e', t) <- infer h e
      return (m :< WT.BoxIntro letSeq' e', m :< WT.Box t)
    m :< WT.BoxIntroLift _ e -> do
      (e', t) <- infer h e
      require h VK.Actual LiftTarget m t
      return (m :< WT.BoxIntroLift (Just t) e', m :< WT.Box t)
    m :< WT.EmbedIntro e -> do
      recordEmbedding h
      (e', t) <- infer h e
      return (m :< WT.EmbedIntro e', m :< WT.Embed t)
    m :< WT.BoxElim castSeq mxt e1 uncastSeq e2 -> do
      (castSeq', mxt', e1', uncastSeq') <- inferBoxElimHead h castSeq mxt e1 uncastSeq
      (e2', t2) <- infer h e2
      return (m :< WT.BoxElim castSeq' mxt' e1' uncastSeq' e2', t2)
    m :< WT.CodeIntro codeVariant e -> do
      (e', t) <- infer h e
      requirePromotable h codeVariant m t
      return (m :< WT.CodeIntro codeVariant e', m :< WT.Code t)
    m :< WT.CodeElim e -> do
      tInner <- liftIO $ newTypeHole h m (varEnv h)
      e' <- check h e (m :< WT.Code tInner)
      return (m :< WT.CodeElim e', tInner)
    m :< WT.TauIntro ty -> do
      ty' <- inferType h ty
      return (m :< WT.TauIntro ty', m :< WT.Tau)
    m :< WT.TauElim mkx e1 e2 -> do
      (e1', h') <- inferTauElimHead h mkx e1
      (e2', t2') <- infer h' e2
      return (m :< WT.TauElim mkx e1' e2', t2')
    m :< WT.Let mxt e1 e2 -> do
      (mxt', e1') <- elaborateLetBinding h mxt e1
      (e2', t2') <- infer h e2
      return (m :< WT.Let mxt' e1' e2', t2')
    _ :< WT.LetType xt t e -> do
      h' <- inferLetTypeHead h xt t
      infer h' e
    m :< WT.Invoke tropeNames body -> do
      (body', bodyType) <- infer h body
      return (m :< WT.Invoke tropeNames body', bodyType)
    m :< WT.Prim prim ->
      case prim of
        WPV.Int t v -> do
          t' <- inferType (h {varEnv = []}) t
          return (m :< WT.Prim (WPV.Int t' v), t')
        WPV.Float t v -> do
          t' <- inferType (h {varEnv = []}) t
          return (m :< WT.Prim (WPV.Float t' v), t')
        WPV.Op op -> do
          primOpType <- liftIO $ primOpToType h m op
          return (m :< WT.Prim prim, primOpType)
        WPV.String coreModuleID t text -> do
          t' <- inferType (h {varEnv = []}) t
          return (m :< WT.Prim (WPV.String coreModuleID t' text), t')
        WPV.NoeticString t text -> do
          t' <- inferType (h {varEnv = []}) t
          return (m :< WT.Prim (WPV.NoeticString t' text), m :< WT.BoxNoema t')
        WPV.NoeticBinary t bytes -> do
          t' <- inferType (h {varEnv = []}) t
          return (m :< WT.Prim (WPV.NoeticBinary t' bytes), m :< WT.BoxNoema t')
        WPV.Text text -> do
          return (m :< WT.Prim (WPV.Text text), m :< WT.PrimType PT.Text)
        WPV.Blob bytes -> do
          return (m :< WT.Prim (WPV.Blob bytes), m :< WT.PrimType PT.Blob)
        WPV.Rune _ -> do
          return (m :< WT.Prim prim, m :< WT.PrimType PT.Rune)
    m :< WT.Magic (M.WeakMagic magic) -> do
      case magic of
        M.LowMagic lowMagic -> do
          case lowMagic of
            LM.Cast from to value -> do
              from' <- inferType h from
              to' <- inferType h to
              value' <- check h value from'
              return (m :< WT.Magic (M.WeakMagic $ M.LowMagic $ LM.Cast from' to' value'), to')
            LM.Store t unit value pointer -> do
              t' <- inferType h t
              unit' <- inferType h unit
              value' <- check h value t'
              pointer' <- check h pointer (m :< WT.PrimType PT.Pointer)
              return (m :< WT.Magic (M.WeakMagic $ M.LowMagic $ LM.Store t' unit' value' pointer'), unit')
            LM.Load t pointer -> do
              t' <- inferType h t
              pointer' <- check h pointer (m :< WT.PrimType PT.Pointer)
              return (m :< WT.Magic (M.WeakMagic $ M.LowMagic $ LM.Load t' pointer'), t')
            LM.Shift pointer offset -> do
              let pointerType = m :< WT.PrimType PT.Pointer
              pointer' <- check h pointer pointerType
              offset' <- check h offset (WT.intType m)
              return (m :< WT.Magic (M.WeakMagic $ M.LowMagic $ LM.Shift pointer' offset'), pointerType)
            LM.Alloca lt size -> do
              size' <- check h size (WT.intType m)
              lt' <- inferType h lt
              return (m :< WT.Magic (M.WeakMagic $ M.LowMagic $ LM.Alloca lt' size'), m :< WT.PrimType PT.Pointer)
            LM.External _ _ funcName args varArgs -> do
              (domList, cod) <- lookupForeignFunction h m funcName
              ensureArityCorrectness h term (length domList) (length args)
              args' <- zipWithM (check h) args domList
              varArgs' <- forM varArgs $ \(e, t) -> do
                t' <- inferType h t
                e' <- check h e t'
                return (e', t')
              case cod of
                FCT.Cod c -> do
                  return (m :< WT.Magic (M.WeakMagic $ M.LowMagic $ LM.External domList (FCT.Cod c) funcName args' varArgs'), c)
                FCT.Void -> do
                  let voidType = m :< WT.Void
                  return (m :< WT.Magic (M.WeakMagic $ M.LowMagic $ LM.External domList FCT.Void funcName args' varArgs'), voidType)
            LM.Global name _ -> do
              t <- lookupForeignVariable h m name
              return (m :< WT.Magic (M.WeakMagic $ M.LowMagic $ LM.Global name t), t)
            LM.OpaqueValue e -> do
              (e', t) <- infer h e
              return (m :< WT.Magic (M.WeakMagic $ M.LowMagic $ LM.OpaqueValue e'), t)
            LM.CallType func arg1 arg2 arg3 -> do
              (func', _) <- infer h func
              arg1' <- check h arg1 (WT.intType m)
              (arg2', _) <- infer h arg2
              (arg3', _) <- infer h arg3
              resultType <- liftIO $ newTypeHole h m (varEnv h)
              return (m :< WT.Magic (M.WeakMagic $ M.LowMagic $ LM.CallType func' arg1' arg2' arg3'), resultType)
        M.Calloc sizeType num size -> do
          sizeType' <- inferType h sizeType
          num' <- check h num sizeType'
          size' <- check h size sizeType'
          return (m :< WT.Magic (M.WeakMagic $ M.Calloc sizeType' num' size'), m :< WT.PrimType PT.Pointer)
        M.Malloc sizeType size -> do
          sizeType' <- inferType h sizeType
          size' <- check h size sizeType'
          return (m :< WT.Magic (M.WeakMagic $ M.Malloc sizeType' size'), m :< WT.PrimType PT.Pointer)
        M.MallocOpaque sizeType size -> do
          sizeType' <- inferType h sizeType
          size' <- check h size sizeType'
          return (m :< WT.Magic (M.WeakMagic $ M.MallocOpaque sizeType' size'), m :< WT.PrimType PT.Pointer)
        M.Realloc sizeType ptr size -> do
          sizeType' <- inferType h sizeType
          ptr' <- check h ptr (m :< WT.PrimType PT.Pointer)
          size' <- check h size sizeType'
          return (m :< WT.Magic (M.WeakMagic $ M.Realloc sizeType' ptr' size'), m :< WT.PrimType PT.Pointer)
        M.Free unitType ptr -> do
          unitType' <- inferType h unitType
          ptr' <- check h ptr (m :< WT.PrimType PT.Pointer)
          return (m :< WT.Magic (M.WeakMagic $ M.Free unitType' ptr'), unitType')
        M.InspectType mid typeValueExpr typeExpr -> do
          typeValueExpr' <- inferType h typeValueExpr
          typeExpr' <- inferType h typeExpr
          return (m :< WT.Magic (M.WeakMagic $ M.InspectType mid typeValueExpr' typeExpr'), typeValueExpr')
        M.EqType moduleID typeExpr1 typeExpr2 -> do
          typeExpr1' <- inferType h typeExpr1
          typeExpr2' <- inferType h typeExpr2
          let boolSGL = SGL.new moduleID SL.boolLocator
          let boolTypeDD = DD.newByGlobalLocator boolSGL BN.boolType
          let boolTypeVar = m :< WT.TVarGlobal AttrVG.constLike boolTypeDD
          let boolType = m :< WT.TyApp boolTypeVar []
          return (m :< WT.Magic (M.WeakMagic $ M.EqType moduleID typeExpr1' typeExpr2'), boolType)
        M.ShowType typeExpr -> do
          typeExpr' <- inferType h typeExpr
          return (m :< WT.Magic (M.WeakMagic $ M.ShowType typeExpr'), m :< WT.PrimType PT.Text)
        M.TextCons rune text -> do
          rune' <- check h rune (m :< WT.PrimType PT.Rune)
          text' <- check h text (m :< WT.PrimType PT.Text)
          return (m :< WT.Magic (M.WeakMagic $ M.TextCons rune' text'), m :< WT.PrimType PT.Text)
        M.TextUncons moduleID text -> do
          text' <- check h text (m :< WT.PrimType PT.Text)
          let eitherSGL = SGL.new moduleID SL.eitherLocator
          let unitSGL = SGL.new moduleID SL.unitLocator
          let pairSGL = SGL.new moduleID SL.pairLocator
          let eitherTypeDD = DD.newByGlobalLocator eitherSGL BN.eitherType
          let unitTypeDD = DD.newByGlobalLocator unitSGL BN.unitType
          let pairTypeDD = DD.newByGlobalLocator pairSGL BN.pairType
          let binaryTypeAttr = AttrVG.new (Arity.fromInt 2)
          let eitherTypeVar = m :< WT.TVarGlobal binaryTypeAttr eitherTypeDD
          let unitTypeVar = m :< WT.TVarGlobal AttrVG.constLike unitTypeDD
          let pairTypeVar = m :< WT.TVarGlobal binaryTypeAttr pairTypeDD
          let runeType = m :< WT.PrimType PT.Rune
          let textType' = m :< WT.PrimType PT.Text
          let pairType = m :< WT.TyApp pairTypeVar [runeType, textType']
          let eitherType = m :< WT.TyApp eitherTypeVar [unitTypeVar, pairType]
          return (m :< WT.Magic (M.WeakMagic $ M.TextUncons moduleID text'), eitherType)
        M.MakeSwitch moduleID key fallback clauses -> do
          let intType = WT.intType m
          hole <- liftIO $ newTypeHole h m (varEnv h)
          let fallbackType = m :< WT.Code hole
          key' <- check h key (m :< WT.Code intType)
          fallback' <- check h fallback fallbackType
          let clauseType = makeWeakPairType m moduleID intType fallbackType
          clauses' <- check h clauses $ makeWeakListType m moduleID clauseType
          return (m :< WT.Magic (M.WeakMagic $ M.MakeSwitch moduleID key' fallback' clauses'), fallbackType)
        M.FreeVariables moduleID code -> do
          hole <- liftIO $ newTypeHole h m (varEnv h)
          code' <- check h code (m :< WT.Code hole)
          let variablesType = makeWeakListType m moduleID (makeWeakCodeVariableType m moduleID)
          return (m :< WT.Magic (M.WeakMagic $ M.FreeVariables moduleID code'), variablesType)
        M.CompileError msg -> do
          msg' <- check h msg (m :< WT.PrimType PT.Text)
          resultType <- liftIO $ newTypeHole h m (varEnv h)
          return (m :< WT.Magic (M.WeakMagic $ M.CompileError msg'), resultType)
        M.GetOriginFileName -> do
          return (m :< WT.Magic (M.WeakMagic M.GetOriginFileName), m :< WT.PrimType PT.Text)
        M.GetOriginLine -> do
          let intType = WT.intType m
          return (m :< WT.Magic (M.WeakMagic M.GetOriginLine), intType)
        M.GetOriginColumn -> do
          let intType = WT.intType m
          return (m :< WT.Magic (M.WeakMagic M.GetOriginColumn), intType)
    m :< WT.Annotation logLevel annot e -> do
      (e', t) <- infer h e
      case annot of
        Annotation.Type _ -> do
          return (m :< WT.Annotation logLevel (Annotation.Type t) e', t)

check :: Handle -> WT.WeakTerm -> WT.WeakType -> App WT.WeakTerm
check h term expected =
  case term of
    m :< WT.PiIntro attr impParams expParams defaultParams e ->
      fst <$> inferPiIntro h m (Just expected) attr impParams expParams defaultParams e
    m :< WT.PiElim spec e impArgs expArgs defaultArgs ->
      fst <$> inferApplication h m (Just expected) spec e impArgs expArgs defaultArgs
    m :< WT.PiElimExact e -> do
      lam <- expandPiElimExact h m e
      check h lam expected
    m :< WT.DataElim isNoetic oets tree -> do
      oets' <- inferScrutinees h oets
      tree' <- checkDecisionTree m h expected tree
      return $ m :< WT.DataElim isNoetic oets' tree'
    m :< WT.BoxIntro letSeq e -> do
      letSeq' <- inferQuoteSeq h letSeq FromNoema
      (e', _) <- checkContent h m (\t -> m :< WT.Box t) expected e
      return $ m :< WT.BoxIntro letSeq' e'
    m :< WT.BoxIntroLift _ e -> do
      (e', t) <- checkContent h m (\t -> m :< WT.Box t) expected e
      require h VK.Actual LiftTarget m t
      return $ m :< WT.BoxIntroLift (Just t) e'
    m :< WT.EmbedIntro e -> do
      recordEmbedding h
      (e', _) <- checkContent h m (\t -> m :< WT.Embed t) expected e
      return $ m :< WT.EmbedIntro e'
    m :< WT.BoxElim castSeq mxt e1 uncastSeq e2 -> do
      (castSeq', mxt', e1', uncastSeq') <- inferBoxElimHead h castSeq mxt e1 uncastSeq
      e2' <- check h e2 expected
      return $ m :< WT.BoxElim castSeq' mxt' e1' uncastSeq' e2'
    m :< WT.CodeIntro codeVariant e -> do
      (e', t) <- checkContent h m (\t -> m :< WT.Code t) expected e
      requirePromotable h codeVariant m t
      return $ m :< WT.CodeIntro codeVariant e'
    m :< WT.CodeElim e -> do
      e' <- check h e (m :< WT.Code expected)
      return $ m :< WT.CodeElim e'
    m :< WT.TauElim mkx e1 e2 -> do
      (e1', h') <- inferTauElimHead h mkx e1
      e2' <- check h' e2 expected
      return $ m :< WT.TauElim mkx e1' e2'
    m :< WT.Let mxt e1 e2 -> do
      (mxt', e1') <- elaborateLetBinding h mxt e1
      e2' <- check h e2 expected
      return $ m :< WT.Let mxt' e1' e2'
    _ :< WT.LetType xt t e -> do
      h' <- inferLetTypeHead h xt t
      check h' e expected
    m :< WT.Invoke tropeNames body -> do
      body' <- check h body expected
      return $ m :< WT.Invoke tropeNames body'
    m :< WT.Magic (M.WeakMagic (M.LowMagic (LM.OpaqueValue e))) -> do
      e' <- check h e expected
      return $ m :< WT.Magic (M.WeakMagic $ M.LowMagic $ LM.OpaqueValue e')
    m :< WT.Annotation logLevel (Annotation.Type _) e -> do
      e' <- check h e expected
      return $ m :< WT.Annotation logLevel (Annotation.Type expected) e'
    _ -> do
      (term', t) <- infer h term
      liftIO $ Constraint.insert (constraintHandle h) expected t
      return term'

checkContent ::
  Handle ->
  Hint ->
  (WT.WeakType -> WT.WeakType) ->
  WT.WeakType ->
  WT.WeakTerm ->
  App (WT.WeakTerm, WT.WeakType)
checkContent h m wrap expected e = do
  t <- liftIO $ newTypeHole h m (varEnv h)
  liftIO $ Constraint.insert (constraintHandle h) expected (wrap t)
  e' <- check h e t
  return (e', t)

recordEmbedding :: Handle -> App ()
recordEmbedding h =
  liftIO $ forM_ (currentDefinition h) $ \x -> modifyIORef' (embeddingDefs h) $ S.insert x

expandPiElimExact :: Handle -> Hint -> WT.WeakTerm -> App WT.WeakTerm
expandPiElimExact h m e = do
  (e', t) <- infer h e
  t' <- resolveType h t
  case t' of
    _ :< WT.Pi piKind impParams expParams _ codType -> do
      impArgs' <- mapM (const $ liftIO $ newTypeHole h m (varEnv h)) impParams
      let subType = Subst.makeTypeSubst (map getBinderIdent impParams) impArgs'
      expParams' <- substTermBinders h subType expParams
      let expArgs'' = map (\(mx, _, x, _) -> mx :< WT.Var x) expParams'
      codType' <- liftIO $ Subst.substType (substHandle h) subType codType
      lamID <- liftIO $ Gensym.newCount (gensymHandle h)
      let isDestPassing =
            case piKind of
              PK.DestPass _ ->
                True
              _ ->
                False
      let attr = AttrL.Attr {lamKind = LK.Normal Nothing isDestPassing codType', identity = lamID}
      let sourceArgs = map (\(_, k, _, _) -> VK.isSource k) expParams'
      let spec = CCS.AsMarked isDestPassing sourceArgs
      let body = m :< WT.PiElim spec e' (ImpArgs.FullySpecified impArgs') expArgs'' (DefaultArgs.ByKey [])
      return $ m :< WT.PiIntro attr [] expParams' [] body
    _ -> do
      typeText <- liftIO $ showTypeInMessage h t'
      raiseError m $ "Expected a function type, but got: " <> typeText

inferScrutinees :: Handle -> [(Ident, WT.WeakTerm, WT.WeakType)] -> App [(Ident, WT.WeakTerm, WT.WeakType)]
inferScrutinees h oets = do
  let (os, es, _) = unzip3 oets
  (es', ts') <- mapAndUnzipM (infer h) es
  liftIO $ forM_ (zip3 os es' ts') $ \(o, mo :< _, t) -> WeakType.insert (weakTypeHandle h) mo o t
  return $ zip3 os es' ts'

inferBoxElimHead ::
  Handle ->
  [(BinderF WT.WeakType, WT.WeakTerm)] ->
  BinderF WT.WeakType ->
  WT.WeakTerm ->
  [(BinderF WT.WeakType, WT.WeakTerm)] ->
  App
    ( [(BinderF WT.WeakType, WT.WeakTerm)],
      BinderF WT.WeakType,
      WT.WeakTerm,
      [(BinderF WT.WeakType, WT.WeakTerm)]
    )
inferBoxElimHead h castSeq mxt e1 uncastSeq = do
  castSeq' <- inferQuoteSeq h castSeq ToNoema
  mxt'@(mx, _, _, t1) <- inferBinder1 h mxt
  e1' <- check h e1 (mx :< WT.Box t1)
  uncastSeq' <- inferQuoteSeq h uncastSeq FromNoema
  return (castSeq', mxt', e1', uncastSeq')

inferTauElimHead :: Handle -> (Hint, VK.VarKind, Ident) -> WT.WeakTerm -> App (WT.WeakTerm, Handle)
inferTauElimHead h (mx, k, x) e1 = do
  let tau = mx :< WT.Tau
  e1' <- check h e1 tau
  liftIO $ WeakType.insert (weakTypeHandle h) mx x tau
  declareTypeAttrs h mx k x tau
  return (e1', extendHandle (mx, k, x, tau) h)

inferLetTypeHead :: Handle -> (Hint, Ident) -> WT.WeakType -> App Handle
inferLetTypeHead h (mx, x) t = do
  (_, kind) <- inferTypeWithKind h t
  liftIO $ WeakType.insert (weakTypeHandle h) mx x kind
  return $ h {typeAliases = IntMap.insert (Ident.toInt x) t (typeAliases h)}

elaborateLetBinding :: Handle -> BinderF WT.WeakType -> WT.WeakTerm -> App (BinderF WT.WeakType, WT.WeakTerm)
elaborateLetBinding h (mx, k, x, t) e1 = do
  t' <- inferType h t
  e1' <- check h e1 t'
  t'' <- resolveType h t'
  liftIO $ WeakType.insert (weakTypeHandle h) mx x t''
  return ((mx, k, x, t''), e1')

inferPiIntro ::
  Handle ->
  Hint ->
  Maybe WT.WeakType ->
  AttrL.Attr WT.WeakType ->
  [BinderF WT.WeakType] ->
  [BinderF WT.WeakType] ->
  [(BinderF WT.WeakType, WT.WeakTerm)] ->
  WT.WeakTerm ->
  App (WT.WeakTerm, WT.WeakType)
inferPiIntro h m expected attr@(AttrL.Attr {lamKind}) impParams expParams defaultParams e = do
  (impParams', h') <- inferImpBinder h impParams
  (expParams', h'') <- inferBinder' h' expParams
  (defaultParams', h''') <- inferImpBinderWithDefaults h'' defaultParams
  let defaultParamBinders = map fst defaultParams'
  lamKind' <- traverse (inferType h''') lamKind
  let codType = LK.getCodType lamKind'
  let piKind = lamPiKind $ LK.getIsDestPassing lamKind'
  let piType = m :< WT.Pi piKind impParams' expParams' defaultParamBinders codType
  case lamKind' of
    LK.Fix kind _ (mx, _, x, _) -> do
      when (kind == LDK.DefineMeta) $ do
        unless (null defaultParams') $ do
          raiseError m "`define-meta` cannot have default parameters"
        forM_ expParams' $ \(mp, _, _, t) ->
          checkIsCodeType h''' mp t
        checkIsCodeType h''' mx codType
      requireSizedForDestination h piKind mx codType
      liftIO $ WeakType.insert (weakTypeHandle h) mx x piType
    LK.Normal {} ->
      requireSizedForDestination h piKind m codType
  liftIO $ forM_ expected $ \expectedType -> Constraint.insert (constraintHandle h) expectedType piType
  e' <- check h''' e codType
  return (m :< WT.PiIntro (attr {AttrL.lamKind = lamKind'}) impParams' expParams' defaultParams' e', piType)

lamPiKind :: Bool -> PK.PiKind
lamPiKind isDestPassing =
  if isDestPassing
    then PK.DestPass False
    else PK.normal

inferApplication ::
  Handle ->
  Hint ->
  Maybe WT.WeakType ->
  CCS.CallConvSpec WT.WeakType ->
  WT.WeakTerm ->
  ImpArgs.ImpArgs WT.WeakType ->
  [WT.WeakTerm] ->
  DefaultArgs.DefaultArgs WT.WeakTerm ->
  App (WT.WeakTerm, WT.WeakType)
inferApplication h m expected spec e impArgs expArgs defaultArgs = do
  etl <- infer h e
  impArgs' <- traverse (fmap fst . inferTypeWithKind h) impArgs
  let (isDestCall, sourceArgs) = CCS.marks (length expArgs) spec
  inferPiElim h m expected etl impArgs' defaultArgs (map Unelaborated expArgs) sourceArgs isDestCall

data Argument
  = Elaborated WT.WeakTerm WT.WeakType
  | Unelaborated WT.WeakTerm

argumentTerm :: Argument -> WT.WeakTerm
argumentTerm arg =
  case arg of
    Elaborated e _ ->
      e
    Unelaborated e ->
      e

elaborateArgument :: Handle -> WT.WeakType -> Argument -> App WT.WeakTerm
elaborateArgument h paramType arg =
  case arg of
    Elaborated e t -> do
      liftIO $ Constraint.insert (constraintHandle h) paramType t
      return e
    Unelaborated e ->
      check h e paramType

inferType :: Handle -> WT.WeakType -> App WT.WeakType
inferType h ty = do
  (ty', kind) <- inferTypeWithKind h ty
  let tau = WT.metaOfType ty :< WT.Tau
  liftIO $ Constraint.insert (constraintHandle h) tau kind
  return ty'

inferTypeWithKind :: Handle -> WT.WeakType -> App (WT.WeakType, WT.WeakType)
inferTypeWithKind h ty =
  case ty of
    _ :< WT.Tau ->
      return (ty, ty)
    m :< WT.TVar x
      | Just t <- IntMap.lookup (Ident.toInt x) (typeAliases h) ->
          inferTypeWithKind h t
      | otherwise -> do
          _ :< k <- WeakType.lookup (weakTypeHandle h) m x
          return (ty, m :< k)
    m :< WT.TVarGlobal _ name -> do
      ensureAliasApplied h m name
      inferGlobalType h m name ty
    m :< WT.TyApp t args -> do
      (t', k) <- inferTypeAppHead h t
      argsWithKinds <- mapM (inferTypeWithKind h) args
      let args' = map fst argsWithKinds
      let argKinds = map snd argsWithKinds
      k' <- resolveType h k
      case k' of
        _ :< WT.Pi _ impParams expParams _ cod -> do
          impParams' <- mapM (const $ liftIO $ newTypeHole h m (varEnv h)) impParams
          let subType = Subst.makeTypeSubst (map getBinderIdent impParams) impParams'
          expParams' <- substTermBinders h subType expParams
          ensureTypeArityCorrectness m (length expParams') (length args')
          forM_ (zip expParams' argKinds) $ \((_, _, _, tParam), tArg) ->
            liftIO $ Constraint.insert (constraintHandle h) tParam tArg
          _ :< cod' <- liftIO $ Subst.substType (substHandle h) subType cod
          return (m :< WT.TyApp t' args', m :< cod')
        _ -> do
          typeText <- liftIO $ showTypeInMessage h k'
          raiseError m $ "Expected a function type, but got: " <> typeText
    m :< WT.Pi piKind impParams expParams defaultParams t -> do
      (impParams', h') <- inferImpBinder h impParams
      (expParams', h'') <- inferBinder' h' expParams
      (defaultParams', h''') <- inferBinder' h'' defaultParams
      t' <- inferType h''' t
      requireSizedForDestination h piKind m t'
      return (m :< WT.Pi piKind impParams' expParams' defaultParams' t', m :< WT.Tau)
    m :< WT.Data attr name es -> do
      (es', _) <- mapAndUnzipM (inferTypeWithKind h) es
      return (m :< WT.Data attr name es', m :< WT.Tau)
    m :< WT.Box t -> do
      t' <- inferType h t
      return (m :< WT.Box t', m :< WT.Tau)
    m :< WT.BoxNoema t -> do
      t' <- inferType h t
      return (m :< WT.BoxNoema t', m :< WT.Tau)
    m :< WT.Embed t -> do
      t' <- inferType h t
      return (m :< WT.Embed t', m :< WT.Tau)
    m :< WT.Code t -> do
      t' <- inferType h t
      return (m :< WT.Code t', m :< WT.Tau)
    m :< WT.PrimType {} ->
      return (ty, m :< WT.Tau)
    m :< WT.Void ->
      return (ty, m :< WT.Tau)
    m :< WT.Resource dd resourceID -> do
      return (m :< WT.Resource dd resourceID, m :< WT.Tau)
    m :< WT.TypeHole holeID _ -> do
      let rawHoleID = HID.reify holeID
      mHoleInfo <- liftIO $ Hole.lookup (holeHandle h) rawHoleID
      case mHoleInfo of
        Just (_ :< holeTerm, _ :< holeType) -> do
          return (m :< holeTerm, m :< holeType)
        Nothing -> do
          let holeArgs = map (\(mx, _, x, _) -> mx :< WT.TVar x) (varEnv h)
          let holeTerm = m :< WT.TypeHole holeID holeArgs
          holeType <- liftIO $ WT.createTypeHole (gensymHandle h) m holeArgs
          liftIO $ Hole.insert (holeHandle h) rawHoleID holeTerm holeType
          return (holeTerm, holeType)

inferTypeAppHead :: Handle -> WT.WeakType -> App (WT.WeakType, WT.WeakType)
inferTypeAppHead h ty =
  case ty of
    m :< WT.TVarGlobal _ name ->
      inferGlobalType h m name ty
    _ ->
      inferTypeWithKind h ty

inferGlobalType :: Handle -> Hint -> DD.DefiniteDescription -> WT.WeakType -> App (WT.WeakType, WT.WeakType)
inferGlobalType h m name ty = do
  _ :< k <- Type.lookup' (typeHandle h) m name
  return (ty, m :< k)

ensureAliasApplied :: Handle -> Hint -> DD.DefiniteDescription -> App ()
ensureAliasApplied h m name = do
  typeDefOrNone <- liftIO $ WeakTypeDef.lookup' (weakTypeDefHandle h) name
  case typeDefOrNone of
    Just (WeakTypeDef.TypeDef {typeDefParams, typeDefBody})
      | not (null typeDefParams),
        not (isDataType typeDefBody) -> do
          aliasName <- readableDDCached h name
          raiseError m $ "The alias `" <> aliasName <> "` is not applied to its arguments"
    _ ->
      return ()

isDataType :: WT.WeakType -> Bool
isDataType ty =
  case ty of
    _ :< WT.Data {} ->
      True
    _ ->
      False

inferImpBinder :: Handle -> [BinderF WT.WeakType] -> App ([BinderF WT.WeakType], Handle)
inferImpBinder h binderList =
  case binderList of
    [] ->
      return ([], h)
    (mx, k, x, t) : rest -> do
      t' <- inferType h t
      declareTypeAttrs h mx k x t'
      liftIO $ WeakType.insert (weakTypeHandle h) mx x t'
      let h' = extendHandle (mx, k, x, t') h
      (rest', h'') <- inferImpBinder h' rest
      return ((mx, k, x, t') : rest', h'')

inferImpBinderWithDefaults :: Handle -> [(BinderF WT.WeakType, WT.WeakTerm)] -> App ([(BinderF WT.WeakType, WT.WeakTerm)], Handle)
inferImpBinderWithDefaults h binderList =
  case binderList of
    [] ->
      return ([], h)
    ((mx, k, x, t), defaultValue) : rest -> do
      t' <- inferType h t
      defaultValue' <- check h defaultValue t'
      liftIO $ WeakType.insert (weakTypeHandle h) mx x t'
      (rest', h') <- inferImpBinderWithDefaults h rest
      return (((mx, k, x, t'), defaultValue') : rest', h')

inferBinder' :: Handle -> [BinderF WT.WeakType] -> App ([BinderF WT.WeakType], Handle)
inferBinder' h binder =
  case binder of
    [] ->
      return ([], h)
    (mx, k, x, t) : xts -> do
      t' <- inferType h t
      when (VK.isSource k) $ do
        require h VK.Sized SourceSlot mx t'
      liftIO $ WeakType.insert (weakTypeHandle h) mx x t'
      (xts', h') <- inferBinder' h xts
      return ((mx, k, x, t') : xts', h')

inferBinder'' :: Handle -> [BinderF WT.WeakType] -> App [BinderF WT.WeakType]
inferBinder'' h binder =
  case binder of
    [] ->
      return []
    (mx, k, x, t) : xts -> do
      t' <- inferType h t
      liftIO $ WeakType.insert (weakTypeHandle h) mx x t'
      xts' <- inferBinder'' h xts
      return $ (mx, k, x, t') : xts'

inferBinder1 :: Handle -> BinderF WT.WeakType -> App (BinderF WT.WeakType)
inferBinder1 h (mx, k, x, t) = do
  t' <- inferType h t
  liftIO $ WeakType.insert (weakTypeHandle h) mx x t'
  return (mx, k, x, t')

inferQuoteSeq ::
  Handle ->
  [(BinderF WT.WeakType, WT.WeakTerm)] ->
  CastDirection ->
  App [(BinderF WT.WeakType, WT.WeakTerm)]
inferQuoteSeq h letSeq castDirection = do
  let (xts, es) = unzip letSeq
  xts' <- inferBinder'' h xts
  (es', ts) <- mapAndUnzipM (infer h) es
  forM_ (zip xts' ts) $ \((m1, _, _, tInner), tOuter@(m2 :< _)) -> do
    case castDirection of
      ToNoema ->
        liftIO $ Constraint.insert (constraintHandle h) tInner (m2 :< WT.BoxNoema tOuter)
      FromNoema ->
        liftIO $ Constraint.insert (constraintHandle h) (m1 :< WT.BoxNoema tInner) tOuter
  return (zip xts' es')

inferArgsTypes ::
  Handle ->
  Subst.TypeSubst ->
  Hint ->
  [(WT.WeakType, WT.WeakType)] ->
  [BinderF WT.WeakType] ->
  App Subst.TypeSubst
inferArgsTypes h sub m args params =
  case (args, params) of
    ([], []) ->
      return sub
    ((ty, tyKind) : rest, (_, _, x, paramKind) : xts) -> do
      paramKind' <- liftIO $ Subst.substType (substHandle h) sub paramKind
      liftIO $ Constraint.insert (constraintHandle h) paramKind' tyKind
      inferArgsTypes h (IntMap.insert (Ident.toInt x) (Subst.TypeValue ty) sub) m rest xts
    _ ->
      raiseError m "Invalid argument passed to inferArgsTypes"

inferPiElim ::
  Handle ->
  Hint ->
  Maybe WT.WeakType ->
  (WT.WeakTerm, WT.WeakType) ->
  ImpArgs.ImpArgs WT.WeakType ->
  DefaultArgs.DefaultArgs WT.WeakTerm ->
  [Argument] ->
  [IsSourceArg] ->
  IsDestCall ->
  App (WT.WeakTerm, WT.WeakType)
inferPiElim h m expected (e, t) impArgs defaultArgsSpec expArgs sourceArgs isDestCall = do
  t' <- resolveType h t
  case t' of
    _ :< WT.Pi piKind impParams expParams defaultParams cod -> do
      ensureDestMarkAgreement m piKind isDestCall
      inferCore (CC.fromPiKind piKind) impParams expParams defaultParams cod
    _ :< WT.BoxNoema (_ :< WT.Pi piKind impParams expParams defaultParams cod) -> do
      ensureDestMarkAgreement m piKind isDestCall
      inferCore (CC.fromNoeticPiKind piKind) impParams expParams defaultParams cod
    _ -> do
      typeText <- liftIO $ showTypeInMessage h t'
      raiseError m $ "Expected a function type, but got: " <> typeText
  where
    inferCore mkKind impParams expParams defaultParams cod = do
      ensureArityCorrectness h e (length expParams) (length expArgs)
      impArgsTyped <- case impArgs of
        ImpArgs.Unspecified ->
          mapM (createImpArgFromParam h m) impParams
        ImpArgs.FullySpecified impArgs' -> do
          ensureImplicitArityCorrectness h e (length impParams) (length impArgs')
          mapM (inferTypeWithKind h) impArgs'
      subType <- inferArgsTypes h IntMap.empty m impArgsTyped impParams
      let impArgs' = map fst impArgsTyped
      requireAttrsForInstantiation h m impParams impArgs'
      let hasSourceSlot = any (\(_, k, _, _) -> VK.isSource k) expParams
      when (hasSourceSlot || or sourceArgs) $
        forM_ (zip3 expParams sourceArgs expArgs) $ \(param, isSourceArg, arg) ->
          ensureSourceMarkAgreement param isSourceArg (argumentTerm arg)
      argumentConventions <- do
        params' <- substTermBinders h subType (expParams ++ defaultParams)
        return $ map sourceArgumentConvention params'
      _ :< cod' <- liftIO $ Subst.substType (substHandle h) subType cod
      forM_ expected $ \expectedType ->
        liftIO $ Constraint.insert (constraintHandle h) expectedType (m :< cod')
      expArgs' <- forM (zip expArgs expParams) $ \(arg, (_, _, _, paramType)) -> do
        paramType' <- liftIO $ Subst.substType (substHandle h) subType paramType
        elaborateArgument h paramType' arg
      defaultArgsOverrides <- resolveDefaultOverrides e defaultParams defaultArgsSpec
      defaultParams' <- substTermBinders h subType defaultParams
      defaultArgsOverrides' <- forM (zip defaultParams' defaultArgsOverrides) $ \((_, _, _, tParam), mOverride) -> do
        forM mOverride $ \override -> do
          tParam' <- inferType h tParam
          check h override tParam'
      let defaultArgsAligned = DefaultArgs.Aligned defaultArgsOverrides'
      let conv = CC.withArguments argumentConventions $ mkKind (m :< cod')
      let elim = WT.PiElim (CCS.Resolved conv) e (ImpArgs.FullySpecified impArgs') expArgs' defaultArgsAligned
      return (m :< elim, m :< cod')

sourceArgumentConvention :: BinderF WT.WeakType -> CC.Argument WT.WeakType
sourceArgumentConvention (_, k, _, slotType) =
  if VK.isSource k
    then CC.Source slotType
    else CC.Plain

ensureDestMarkAgreement :: Hint -> PK.PiKind -> IsDestCall -> App ()
ensureDestMarkAgreement m piKind isDestCall = do
  let isDestPassing = case piKind of
        PK.DestPass _ ->
          True
        _ ->
          False
  case (isDestPassing, isDestCall) of
    (True, False) ->
      raiseError m "This function passes its result through a destination, so its argument list must be introduced with `@`"
    (False, True) ->
      raiseError m "This function returns its result, so its argument list must not be introduced with `@`"
    _ ->
      return ()

ensureSourceMarkAgreement :: BinderF WT.WeakType -> IsSourceArg -> WT.WeakTerm -> App ()
ensureSourceMarkAgreement (_, k, x, _) isSourceArg (mArg :< _) = do
  let name = if isHole x then "_" else Ident.toText x
  case (VK.isSource k, isSourceArg) of
    (True, False) ->
      raiseError mArg $
        "The parameter `" <> name <> "` is a source-passing slot, so this argument must be marked with `~`"
    (False, True) ->
      raiseError mArg $
        "The parameter `" <> name <> "` is an ordinary parameter, so this argument must not be marked with `~`"
    _ ->
      return ()

createImpArgFromParam ::
  Handle ->
  Hint ->
  BinderF WT.WeakType ->
  App (WT.WeakType, WT.WeakType)
createImpArgFromParam h m (_, _, _, _paramKind) = do
  (holeType, holeKind) <- liftIO $ newTypedHole h m (varEnv h)
  return (holeType, holeKind) -- fixme: constrain paramKind

resolveDefaultOverrides ::
  WT.WeakTerm ->
  [BinderF WT.WeakType] ->
  DefaultArgs.DefaultArgs a ->
  App [Maybe a]
resolveDefaultOverrides function defaultParams defaultArgs = do
  let defaultKeys = map (\(_, _, x, _) -> Ident.toText x) defaultParams
  let (m :< _) = function
  case defaultArgs of
    DefaultArgs.ByKey kvs -> do
      let (ks, _) = unzip kvs
      ensureDefaultKeyLinearity m ks
      checkDefaultKeyRedundancy m defaultKeys ks
      let keyMap = Map.fromList kvs
      return $ map (`Map.lookup` keyMap) defaultKeys
    DefaultArgs.Aligned xs -> do
      when (length xs /= length defaultParams) $ do
        raiseError m "Default argument arity mismatch"
      return xs

newTypeHole :: Handle -> Hint -> BoundVarEnv -> IO WT.WeakType
newTypeHole h m varEnv = do
  fst <$> newTypedHole h m varEnv

newTypedHole :: Handle -> Hint -> BoundVarEnv -> IO (WT.WeakType, WT.WeakType)
newTypedHole h m varEnv = do
  i <- HID.HoleID <$> Gensym.newCount (gensymHandle h)
  j <- HID.HoleID <$> Gensym.newCount (gensymHandle h)
  let holeArgs = map (\(mx, _, x, _) -> mx :< WT.TVar x) varEnv
  let holeType = m :< WT.TypeHole i holeArgs
  let holeKind = m :< WT.TypeHole j holeArgs
  Hole.insert (holeHandle h) (HID.reify i) holeType holeKind
  return (holeType, holeKind)

data CastDirection
  = FromNoema
  | ToNoema

checkDecisionTree ::
  Hint ->
  Handle ->
  WT.WeakType ->
  DT.DecisionTree WT.WeakType WT.WeakTerm ->
  App (DT.DecisionTree WT.WeakType WT.WeakTerm)
checkDecisionTree m h answerType tree =
  case tree of
    DT.Leaf ys letSeq body -> do
      letSeq' <- mapM (uncurry (elaborateLetBinding h)) letSeq
      body' <- check h body answerType
      return $ DT.Leaf ys letSeq' body'
    DT.Unreachable ->
      return DT.Unreachable
    DT.Switch (cursor, _) (fallbackClause, clauseList) -> do
      cursorType <- WeakType.lookup (weakTypeHandle h) m cursor
      clauseList' <- mapM (checkClause h cursorType answerType) clauseList
      fallbackClause' <- checkDecisionTree m h answerType fallbackClause
      return $ DT.Switch (cursor, cursorType) (fallbackClause', clauseList')

checkClause ::
  Handle ->
  WT.WeakType ->
  WT.WeakType ->
  DT.Case WT.WeakType WT.WeakTerm ->
  App (DT.Case WT.WeakType WT.WeakTerm)
checkClause h cursorType answerType decisionCase =
  case decisionCase of
    DT.LiteralCase mPat literal cont -> do
      cont' <- checkDecisionTree mPat h answerType cont
      case literal of
        L.Int _ ->
          return ()
        L.Rune _ ->
          liftIO $ Constraint.insert (constraintHandle h) cursorType (mPat :< WT.PrimType PT.Rune)
      return $ DT.LiteralCase mPat literal cont'
    DT.ConsCase record@DT.ConsCaseRecord {..} -> do
      let m = mCons
      let (dataTermList, _) = unzip dataArgs
      typedDataArgs' <- mapM (inferTypeWithKind h) dataTermList
      consImpBinders' <- declareConsImpParams h m consDD (map fst typedDataArgs') consImpBinders
      (consImpBinders'', h') <- inferImpBinder h consImpBinders'
      (consBinders', _) <- inferBinder' h' consBinders
      let arity = Arity.fromInt $ length dataArgs + length consImpBinders + length consBinders
      let isDestPassing = False
      let attr = AttrVG.Attr {..}
      let consImpTypes = map (\(mx, _, x, _) -> mx :< WT.TVar x) consImpBinders''
      let impArgs = ImpArgs.FullySpecified $ map fst typedDataArgs' ++ consImpTypes
      let consVar = m :< WT.VarGlobal attr consDD
      let consApp = m :< WT.PiElim (CCS.AsMarked False []) consVar impArgs [] (DefaultArgs.ByKey [])
      consTerm@(_, consType) <- infer h' consApp
      if isConstLike
        then liftIO $ Constraint.insert (constraintHandle h) cursorType consType
        else do
          let impConsArgs = ImpArgs.FullySpecified []
          let expConsArgs = map (\(mx, _, x, t) -> Elaborated (mx :< WT.Var x) t) consBinders'
          (_, tPat) <- inferPiElim h' m Nothing consTerm impConsArgs (DefaultArgs.ByKey []) expConsArgs [] False
          liftIO $ Constraint.insert (constraintHandle h) cursorType tPat
      cont' <- checkDecisionTree m h' answerType cont
      return $
        DT.ConsCase
          record
            { DT.dataArgs = typedDataArgs',
              DT.consImpBinders = consImpBinders'',
              DT.consBinders = consBinders',
              DT.cont = cont'
            }

declareConsImpParams ::
  Handle ->
  Hint ->
  DD.DefiniteDescription ->
  [WT.WeakType] ->
  [BinderF WT.WeakType] ->
  App [BinderF WT.WeakType]
declareConsImpParams h m consDD dataTypes consImpParams = do
  consType <- Type.lookup' (typeHandle h) m consDD
  case consType of
    _ :< WT.Pi _ impParams _ _ _ -> do
      let (dataParams, declaredConsImpParams) = splitAt (length dataTypes) impParams
      let dataSub = Subst.makeTypeSubst (map getBinderIdent dataParams) dataTypes
      let consImpTypes = map (\(mx, _, x, _) -> mx :< WT.TVar x) consImpParams
      let consImpSub = Subst.makeTypeSubst (map getBinderIdent declaredConsImpParams) consImpTypes
      let sub = IntMap.union dataSub consImpSub
      forM (zip consImpParams declaredConsImpParams) $ \((mx, _, x, _), (_, k, _, t)) -> do
        t' <- liftIO $ Subst.substType (substHandle h) sub t
        return (mx, k, x, t')
    _ ->
      raiseCritical m $ "The type of the constructor `" <> DD.reify consDD <> "` is not a function type"

resolveType :: Handle -> WT.WeakType -> App WT.WeakType
resolveType h t = do
  sub <- Unify.unifyCurrentConstraints h
  reduceWeakType' h sub t

reduceWeakType' :: Handle -> THS.TypeHoleSubst -> WT.WeakType -> App WT.WeakType
reduceWeakType' h holeSubst =
  reduceWeakTypeWithin h holeSubst (reductionLimit h)

reduceWeakTypeWithin :: Handle -> THS.TypeHoleSubst -> Int -> WT.WeakType -> App WT.WeakType
reduceWeakTypeWithin h holeSubst budget t = do
  case t of
    m :< WT.TypeHole holeID args -> do
      case THS.lookup holeID holeSubst of
        Nothing ->
          return t
        Just (xs, body)
          | length xs == length args -> do
              ensureUnfoldingBudget h m budget
              let sub = Subst.makeTypeSubst xs args
              body' <- liftIO $ Subst.substType (substHandle h) sub body
              reduceWeakTypeWithin h holeSubst (budget - 1) body'
          | otherwise ->
              raiseError m "Arity mismatch"
    m :< WT.TyApp (_ :< WT.TVarGlobal _ name) args -> do
      mDef <- liftIO $ WeakTypeDef.lookup' (weakTypeDefHandle h) name
      case mDef of
        Just def
          | length args == length (WeakTypeDef.typeDefParams def) -> do
              ensureUnfoldingBudget h m budget
              let sub = Subst.makeTypeSubst (map getBinderIdent (WeakTypeDef.typeDefParams def)) args
              body' <- liftIO $ Subst.substType (substHandle h) sub (WeakTypeDef.typeDefBody def)
              reduceWeakTypeWithin h holeSubst (budget - 1) body'
        _ ->
          return t
    m :< WT.BoxNoema tInner -> do
      tInner' <- reduceWeakTypeWithin h holeSubst budget tInner
      return $ m :< WT.BoxNoema tInner'
    _ ->
      return t

lookupForeignFunction :: Handle -> Hint -> EN.ExternalName -> App ([WT.WeakType], FCT.ForeignCodType WT.WeakType)
lookupForeignFunction h m name = do
  sig <- WeakDecl.lookup (weakDeclHandle h) m (DN.Ext name)
  case sig of
    F.Function domList cod ->
      return (domList, cod)
    F.Variable _ ->
      raiseError m $ "`" <> EN.reify name <> "` is declared as a variable"

lookupForeignVariable :: Handle -> Hint -> EN.ExternalName -> App WT.WeakType
lookupForeignVariable h m name = do
  sig <- WeakDecl.lookup (weakDeclHandle h) m (DN.Ext name)
  case sig of
    F.Variable t ->
      return t
    F.Function {} ->
      raiseError m $ "`" <> EN.reify name <> "` is declared as a function"

ensureArityCorrectness :: Handle -> WT.WeakTerm -> Int -> Int -> App ()
ensureArityCorrectness h function expected found = do
  when (expected /= found) $ do
    case function of
      m :< WT.VarGlobal _ name -> do
        name' <- readableDDCached h name
        raiseError m $
          "The function `"
            <> name'
            <> "` expects "
            <> T.pack (show expected)
            <> " arguments, but found "
            <> T.pack (show found)
            <> "."
      m :< _ ->
        raiseError m $
          "This function expects "
            <> T.pack (show expected)
            <> " arguments, but found "
            <> T.pack (show found)
            <> "."

ensureImplicitArityCorrectness :: Handle -> WT.WeakTerm -> Int -> Int -> App ()
ensureImplicitArityCorrectness h function expected found = do
  when (expected /= found) $ do
    case function of
      m :< WT.VarGlobal _ name -> do
        name' <- readableDDCached h name
        raiseError m $
          "The function `"
            <> name'
            <> "` expects "
            <> T.pack (show expected)
            <> " implicit arguments, but found "
            <> T.pack (show found)
            <> "."
      m :< _ ->
        raiseError m $
          "This function expects "
            <> T.pack (show expected)
            <> " implicit arguments, but found "
            <> T.pack (show found)
            <> "."

readableDDCached :: Handle -> DD.DefiniteDescription -> App T.Text
readableDDCached h dd = do
  modulePathMap <- liftIO $ ModulePath.get $ Global.modulePathHandle (globalHandle h)
  return $ ModulePath.renderDD modulePathMap dd

ensureDefaultKeyLinearity :: Hint -> [T.Text] -> App ()
ensureDefaultKeyLinearity m ks = do
  let counts = Map.fromListWith (+) $ map (\k -> (k, 1 :: Int)) ks
  let nonLinear = Map.keys $ Map.filter (> 1) counts
  unless (null nonLinear) $ do
    raiseError m $
      "The following fields are defined more than once:\n"
        <> ParamKey.showKeyList nonLinear

checkDefaultKeyRedundancy :: Hint -> [T.Text] -> [T.Text] -> App ()
checkDefaultKeyRedundancy m allowedKeys ks = do
  let allowedSet = S.fromList allowedKeys
  let diff = filter (`S.notMember` allowedSet) ks
  unless (null diff) $ do
    raiseError m $ "The following field(s) are redundant:\n" <> ParamKey.showKeyList diff

ensureTypeArityCorrectness :: Hint -> Int -> Int -> App ()
ensureTypeArityCorrectness m expected found = do
  when (expected /= found) $ do
    raiseError m $
      "This type expects "
        <> T.pack (show expected)
        <> " arguments, but found "
        <> T.pack (show found)
        <> "."

primOpToType :: Handle -> Hint -> PrimOp -> IO WT.WeakType
primOpToType h m op = do
  let (domList, cod) = getTypeInfo op
  xs <- mapM (const (Gensym.newIdentFromText (gensymHandle h) "_")) domList
  let domList' = map (\pt -> m :< WT.PrimType pt) domList
  let xts = zipWith (\x t -> (m, VK.normal, x, t)) xs domList'
  let cod' = m :< WT.PrimType cod
  return $ m :< WT.Pi PK.normal [] xts [] cod'

checkIsCodeType :: Handle -> Hint -> WT.WeakType -> App ()
checkIsCodeType h m t = do
  tInner <- liftIO $ newTypeHole h m (varEnv h)
  liftIO $ Constraint.insert (constraintHandle h) (m :< WT.Code tInner) t

declareTypeAttrs :: Handle -> Hint -> VK.VarKind -> Ident -> WT.WeakType -> App ()
declareTypeAttrs h m k x kind = do
  let attrs = closedTypeAttrs k
  unless (S.null attrs) $ do
    liftIO $ Constraint.insert (constraintHandle h) (m :< WT.Tau) kind
    liftIO $ modifyIORef' (attributedTypeVars h) $ IntMap.insertWith S.union (Ident.toInt x) attrs

closedTypeAttrs :: VK.VarKind -> S.Set VK.TypeAttr
closedTypeAttrs k =
  S.unions $ map VK.attrClosure $ VK.attrList k

require :: Handle -> VK.TypeAttr -> ObligationSite -> Hint -> WT.WeakType -> App ()
require h attr site m t = do
  liftIO $ modifyIORef' (typeObligations h) (TypeObligation attr site m t :)

requirePromotable :: Handle -> CV.CodeVariant -> Hint -> WT.WeakType -> App ()
requirePromotable h codeVariant m t =
  case codeVariant of
    CV.CodeVariantC ->
      require h VK.Actual PromoteTarget m t
    CV.CodeVariantK ->
      return ()

requireSizedForDestination :: Handle -> PK.PiKind -> Hint -> WT.WeakType -> App ()
requireSizedForDestination h piKind m cod =
  case piKind of
    PK.DestPass _ ->
      require h VK.Sized Destination m cod
    _ ->
      return ()

requireAttrsForInstantiation :: Handle -> Hint -> [BinderF WT.WeakType] -> [WT.WeakType] -> App ()
requireAttrsForInstantiation h m params args =
  forM_ (zip params args) $ \((_, k, _, _), t) ->
    forM_ (S.toAscList (closedTypeAttrs k)) $ \attr -> do
      require h attr Instantiation m t

substTermBinders :: Handle -> Subst.TypeSubst -> [BinderF WT.WeakType] -> App [BinderF WT.WeakType]
substTermBinders h sub binders = do
  liftIO $ Subst.substTermBinders (substHandle h) sub binders
