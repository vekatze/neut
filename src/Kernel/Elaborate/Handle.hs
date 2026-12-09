module Kernel.Elaborate.Handle
  ( Handle (..),
    ObligationSite (..),
    ClosureKind (..),
    TypeObligation (..),
    new,
    fillType,
    ensureUnfoldingBudget,
    inline,
    inlineDefinition,
    raiseBlockedValue,
    inlineBinder,
    inlineEnv,
  )
where

import App.App (App)
import App.Run (raiseError)
import Control.Monad (when)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Data.HashMap.Strict qualified as Map
import Data.IORef
import Data.IntMap qualified as IntMap
import Data.Maybe (fromMaybe)
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Time (UTCTime)
import Gensym.Handle qualified as Gensym
import Kernel.Common.Const (defaultReductionLimit)
import Kernel.Common.CreateGlobalHandle qualified as Global
import Kernel.Common.CreateLocalHandle qualified as Local
import Kernel.Common.Handle.Global.Data qualified as Data
import Kernel.Common.Handle.Global.Def qualified as Definition
import Kernel.Common.Handle.Global.Env qualified as Env
import Kernel.Common.Handle.Global.GlobalRemark qualified as GlobalRemark
import Kernel.Common.Handle.Global.Module qualified as GlobalModule
import Kernel.Common.Handle.Global.ModulePath qualified as ModulePath
import Kernel.Common.Handle.Global.OptimizableData qualified as OptimizableData
import Kernel.Common.Handle.Global.ParamKey qualified as ParamKey
import Kernel.Common.Handle.Global.Path qualified as Path
import Kernel.Common.Handle.Global.Platform qualified as Platform
import Kernel.Common.Handle.Global.Trope qualified as Trope
import Kernel.Common.Handle.Global.Type qualified as Type
import Kernel.Common.Handle.Global.TypeDef qualified as TypeDef
import Kernel.Common.Handle.Global.WeakTypeDef qualified as WeakTypeDef
import Kernel.Common.Handle.Local.BranchAgreement qualified as BranchAgreement
import Kernel.Common.Handle.Local.Locator qualified as Locator
import Kernel.Common.Handle.Local.Tag qualified as Tag
import Kernel.Common.Handle.Local.WeakDecl qualified as WeakDecl
import Kernel.Common.Module (Module (moduleReductionLimit))
import Kernel.Common.Module qualified as Module
import Kernel.Common.Source
import Kernel.Common.Trace qualified as Trace
import Kernel.Elaborate.Inline qualified as Inline
import Kernel.Elaborate.Inline.Env qualified as InlineEnv
import Kernel.Elaborate.Inline.Handle qualified as InlineHandle
import Kernel.Elaborate.Internal.Handle.Constraint qualified as Constraint
import Kernel.Elaborate.Internal.Handle.Hole qualified as Hole
import Kernel.Elaborate.Internal.Handle.LocalLogs qualified as LocalLogs
import Kernel.Elaborate.Internal.Handle.WeakType qualified as WeakType
import Kernel.Elaborate.Internal.WeakTerm.Fill qualified as Fill
import Kernel.Elaborate.Trace.Render (FrameInfo, renderSourceTrace, resolveTrace)
import Kernel.Elaborate.TypeHoleSubst qualified as THS
import Language.Common.AttrSpec qualified as AS
import Language.Common.Binder
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.Ident (Ident)
import Language.Common.StrictGlobalLocator qualified as SGL
import Language.Common.VarKind qualified as VK
import Language.Term.Stmt qualified as Stmt
import Language.Term.Subst qualified as TmSubst
import Language.Term.Term qualified as TM
import Language.Term.TraceSites qualified as TraceSites
import Language.WeakTerm.Subst qualified as Subst
import Language.WeakTerm.WeakTerm qualified as WT
import Logger.Hint (Hint)

data Handle = Handle
  { globalHandle :: Global.Handle,
    modulePathMap :: ModulePath.ModulePathMap,
    envHandle :: Env.Handle,
    platformHandle :: Platform.Handle,
    weakTypeDefHandle :: WeakTypeDef.Handle,
    dataHandle :: Data.Handle,
    constraintHandle :: Constraint.Handle,
    holeHandle :: Hole.Handle,
    substHandle :: Subst.Handle,
    termSubstHandle :: TmSubst.Handle,
    typeHandle :: Type.Handle,
    weakDeclHandle :: WeakDecl.Handle,
    branchAgreementHandle :: BranchAgreement.Handle,
    defHandle :: Definition.Handle,
    tropeHandle :: Trope.Handle,
    tagHandle :: Tag.Handle,
    typeDefHandle :: TypeDef.Handle,
    gensymHandle :: Gensym.Handle,
    paramKeyHandle :: ParamKey.Handle,
    localLogsHandle :: LocalLogs.Handle,
    pathHandle :: Path.Handle,
    globalRemarkHandle :: GlobalRemark.Handle,
    weakTypeHandle :: WeakType.Handle,
    optDataHandle :: OptimizableData.Handle,
    currentSource :: Source,
    currentGlobalLocator :: SGL.StrictGlobalLocator,
    cacheTimeStamp :: UTCTime,
    reductionLimit :: Int,
    currentStep :: Int,
    varEnv :: BoundVarEnv,
    typeAliases :: IntMap.IntMap WT.WeakType,
    instanceTable :: IORef InlineHandle.InstanceTable,
    pendingInstanceDefs :: IORef [Stmt.Stmt],
    attributedTypeVars :: IORef (IntMap.IntMap (S.Set VK.TypeAttr)),
    typeObligations :: IORef [TypeObligation],
    embeddingDefs :: IORef (S.Set DD.DefiniteDescription),
    currentDefinition :: Maybe DD.DefiniteDescription,
    statementLabel :: T.Text,
    traceConfig :: Trace.Config
  }

type BoundVarEnv = [BinderF WT.WeakType]

data ObligationSite
  = SourcePassingParam
  | DestinationPassingResult
  | Instantiation
  | LiftTarget
  | InlineField
  | Capture ClosureKind Ident
  | SwitchKey

data ClosureKind
  = FunctionClosure
  | CodeClosure

data TypeObligation
  = TypeObligation AS.AttrSpec ObligationSite Hint WT.WeakType

new :: Gensym.Handle -> Global.Handle -> Trace.Config -> Local.Handle -> Source -> UTCTime -> IO Handle
new gensymHandle globalHandle@(Global.Handle {..}) traceConfig (Local.Handle {..}) currentSource cacheTimeStamp = do
  modulePathMap <- ModulePath.get modulePathHandle
  localLogsHandle <- LocalLogs.new
  let substHandle = Subst.new gensymHandle
  let termSubstHandle = TmSubst.new gensymHandle
  let reductionLimit = fromMaybe defaultReductionLimit $ moduleReductionLimit (sourceModule currentSource)
  constraintHandle <- Constraint.new
  holeHandle <- Hole.new
  weakTypeHandle <- WeakType.new
  let varEnv = []
  let typeAliases = IntMap.empty
  let currentStep = 0
  instanceTable <- newIORef mempty
  pendingInstanceDefs <- newIORef []
  attributedTypeVars <- newIORef IntMap.empty
  typeObligations <- newIORef []
  embeddingDefs <- newIORef S.empty
  let currentDefinition = Nothing
  let statementLabel = ""
  let currentGlobalLocator = Locator.getCurrentGlobalLocator locatorHandle
  return $ Handle {..}

ensureUnfoldingBudget :: Handle -> Hint -> Int -> App ()
ensureUnfoldingBudget h m budget =
  when (budget <= 0) $
    raiseError m $
      "Exceeded the reduction limit of " <> T.pack (show (reductionLimit h))

fillType :: Handle -> THS.TypeHoleSubst -> WT.WeakType -> App WT.WeakType
fillType h sub t = do
  Fill.fillType (Fill.new (substHandle h)) sub t

inline :: Handle -> Hint -> TM.Term -> App TM.Term
inline h m =
  inlineDefinition h m True []

inlineEnv :: Handle -> IO InlineEnv.Env
inlineEnv h = do
  dmap <- Definition.get (defHandle h)
  declaredExpandedSet <- Definition.getDeclaredExpandedSet (defHandle h)
  typeDefMap <- TypeDef.get (typeDefHandle h)
  tropeMap <- Trope.get (tropeHandle h)
  let mainModule = Env.getMainModule (envHandle h)
  return $
    InlineEnv.Env
      { InlineEnv.gensymHandle = gensymHandle h,
        InlineEnv.dmap = dmap,
        InlineEnv.declaredExpandedSet = declaredExpandedSet,
        InlineEnv.typeDefMap = typeDefMap,
        InlineEnv.tropeMap = tropeMap,
        InlineEnv.tagHandle = tagHandle h,
        InlineEnv.dataHandle = dataHandle h,
        InlineEnv.optDataHandle = optDataHandle h,
        InlineEnv.reductionLimit = reductionLimit h,
        InlineEnv.instanceTable = instanceTable h,
        InlineEnv.pendingInstanceDefs = pendingInstanceDefs h,
        InlineEnv.instanceOwner = currentGlobalLocator h,
        InlineEnv.mainModule = mainModule,
        InlineEnv.modulePathMap = modulePathMap h,
        InlineEnv.traceHandle = Global.termTraceHandle (globalHandle h),
        InlineEnv.renderTrace = renderTrace h
      }

renderTrace :: Handle -> [FrameInfo] -> Hint -> T.Text -> IO T.Text
renderTrace h frameInfos leafHint annotation = do
  let moduleDir = T.pack $ Env.getMainModuleDir (envHandle h)
  moduleCacheMap <- GlobalModule.getModuleCacheMap $ Global.moduleHandle (globalHandle h)
  let mainModule = Module.extractModule $ Env.getMainModule (envHandle h)
  renderSourceTrace moduleDir (modulePathMap h) (mainModule : Map.elems moduleCacheMap) (statementLabel h) frameInfos leafHint annotation

raiseBlockedValue :: Handle -> Hint -> TraceSites.Blocker -> App a
raiseBlockedValue h m blocker = do
  (frameInfos, site) <- liftIO $ resolveTrace (Global.termTraceHandle (globalHandle h)) (TraceSites.blockerTraceID blocker)
  traceBlock <- liftIO $ renderTrace h frameInfos (fromMaybe m site) (TraceSites.describeTraceBlocker blocker)
  raiseError m $
    "Expected a compile-time value, but got "
      <> TraceSites.describeBlocker blocker
      <> ":\n\n"
      <> traceBlock

inlineDefinition :: Handle -> Hint -> Bool -> [BinderF TM.Type] -> TM.Term -> App TM.Term
inlineDefinition h m traceEnabled params e = do
  env <- liftIO $ inlineEnv h
  inlineHandle <- liftIO $ Inline.new env m traceEnabled
  Inline.inline (Inline.withBinders params inlineHandle) e

inlineBinder :: Handle -> BinderF TM.Type -> App (BinderF TM.Type)
inlineBinder h (m, k, x, t) = do
  env <- liftIO $ inlineEnv h
  inlineHandle <- liftIO $ Inline.new env m False
  t' <- Inline.inlineType inlineHandle t
  return (m, k, x, t')
