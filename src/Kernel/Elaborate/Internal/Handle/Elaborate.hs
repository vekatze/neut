module Kernel.Elaborate.Internal.Handle.Elaborate
  ( Handle (..),
    ObligationSite (..),
    TypeObligation (..),
    new,
    fillType,
    ensureUnfoldingBudget,
    inline,
    inlineDefinition,
    inlineBinder,
    inlineEnv,
  )
where

import App.App (App)
import App.Run (raiseError)
import Control.Monad (when)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Data.IORef
import Data.IntMap qualified as IntMap
import Data.Maybe (fromMaybe)
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Time (UTCTime)
import Gensym.Handle qualified as Gensym
import Kernel.Common.Const (defaultInlineLimit)
import Kernel.Common.CreateGlobalHandle qualified as Global
import Kernel.Common.CreateLocalHandle qualified as Local
import Kernel.Common.Handle.Global.Data qualified as Data
import Kernel.Common.Handle.Global.Env qualified as Env
import Kernel.Common.Handle.Global.GlobalRemark qualified as GlobalRemark
import Kernel.Common.Handle.Global.ModulePath qualified as ModulePath
import Kernel.Common.Handle.Global.OptimizableData qualified as OptimizableData
import Kernel.Common.Handle.Global.ParamKey qualified as ParamKey
import Kernel.Common.Handle.Global.Path qualified as Path
import Kernel.Common.Handle.Global.Platform qualified as Platform
import Kernel.Common.Handle.Global.Type qualified as Type
import Kernel.Common.Handle.Local.Locator qualified as Locator
import Kernel.Common.Handle.Local.Tag qualified as Tag
import Kernel.Common.Module (Module (moduleInlineLimit))
import Kernel.Common.Source
import Kernel.Common.Trace qualified as Trace
import Kernel.Elaborate.Internal.Handle.Constraint qualified as Constraint
import Kernel.Elaborate.Internal.Handle.Def qualified as Definition
import Kernel.Elaborate.Internal.Handle.Hole qualified as Hole
import Kernel.Elaborate.Internal.Handle.LocalLogs qualified as LocalLogs
import Kernel.Elaborate.Internal.Handle.Trope qualified as Trope
import Kernel.Elaborate.Internal.Handle.TypeDef qualified as TypeDef
import Kernel.Elaborate.Internal.Handle.WeakDecl qualified as WeakDecl
import Kernel.Elaborate.Internal.Handle.WeakType qualified as WeakType
import Kernel.Elaborate.Internal.Handle.WeakTypeDef qualified as WeakTypeDef
import Kernel.Elaborate.Internal.WeakTerm.Fill qualified as Fill
import Kernel.Elaborate.TypeHoleSubst qualified as THS
import Kernel.Parse.Internal.Handle.BranchAgreement qualified as BranchAgreement
import Language.Common.Binder
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.StrictGlobalLocator qualified as SGL
import Language.Common.VarKind qualified as VK
import Language.Term.Inline qualified as Inline
import Language.Term.Inline.Env qualified as InlineEnv
import Language.Term.Inline.Handle qualified as InlineHandle
import Language.Term.Stmt qualified as Stmt
import Language.Term.Subst qualified as TmSubst
import Language.Term.Term qualified as TM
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
    inlineLimit :: Int,
    currentStep :: Int,
    varEnv :: BoundVarEnv,
    typeAliases :: IntMap.IntMap WT.WeakType,
    instanceTable :: IORef InlineHandle.InstanceTable,
    pendingInstanceDefs :: IORef [Stmt.Stmt],
    attributedTypeVars :: IORef (IntMap.IntMap (S.Set VK.TypeAttr)),
    typeObligations :: IORef [TypeObligation],
    embeddingDefs :: IORef (S.Set DD.DefiniteDescription),
    currentDefinition :: Maybe DD.DefiniteDescription,
    traceConfig :: Trace.Config
  }

type BoundVarEnv = [BinderF WT.WeakType]

data ObligationSite
  = SourceSlot
  | Destination
  | Instantiation
  | LiftTarget
  | PromoteTarget
  | InlineField

data TypeObligation
  = TypeObligation VK.TypeAttr ObligationSite Hint WT.WeakType

new :: Gensym.Handle -> Global.Handle -> Trace.Config -> Local.Handle -> Source -> UTCTime -> IO Handle
new gensymHandle globalHandle@(Global.Handle {..}) traceConfig (Local.Handle {..}) currentSource cacheTimeStamp = do
  modulePathMap <- ModulePath.get modulePathHandle
  localLogsHandle <- LocalLogs.new
  let substHandle = Subst.new gensymHandle
  let termSubstHandle = TmSubst.new gensymHandle
  let inlineLimit = fromMaybe defaultInlineLimit $ moduleInlineLimit (sourceModule currentSource)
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
  let currentGlobalLocator = Locator.getCurrentGlobalLocator locatorHandle
  return $ Handle {..}

ensureUnfoldingBudget :: Handle -> Hint -> Int -> App ()
ensureUnfoldingBudget h m budget =
  when (budget <= 0) $
    raiseError m $
      "Exceeded max recursion depth of " <> T.pack (show (inlineLimit h)) <> " while reducing a type"

fillType :: Handle -> THS.TypeHoleSubst -> WT.WeakType -> App WT.WeakType
fillType h sub t = do
  Fill.fillType (Fill.new (substHandle h)) sub t

inline :: Handle -> Hint -> TM.Term -> App TM.Term
inline h m =
  inlineDefinition h m True []

inlineEnv :: Handle -> IO InlineEnv.Env
inlineEnv h = do
  dmap <- Definition.get' (defHandle h)
  declaredMetaSet <- Definition.getDeclaredMetaSet (defHandle h)
  typeDefMap <- TypeDef.get' (typeDefHandle h)
  tropeMap <- Trope.get (tropeHandle h)
  let mainModule = Env.getMainModule (envHandle h)
  return $
    InlineEnv.Env
      { InlineEnv.gensymHandle = gensymHandle h,
        InlineEnv.dmap = dmap,
        InlineEnv.declaredMetaSet = declaredMetaSet,
        InlineEnv.typeDefMap = typeDefMap,
        InlineEnv.tropeMap = tropeMap,
        InlineEnv.tagHandle = tagHandle h,
        InlineEnv.dataHandle = dataHandle h,
        InlineEnv.optDataHandle = optDataHandle h,
        InlineEnv.inlineLimit = inlineLimit h,
        InlineEnv.instanceTable = instanceTable h,
        InlineEnv.pendingInstanceDefs = pendingInstanceDefs h,
        InlineEnv.instanceOwner = currentGlobalLocator h,
        InlineEnv.mainModule = mainModule,
        InlineEnv.modulePathMap = modulePathMap h,
        InlineEnv.traceHandle = Global.termTraceHandle (globalHandle h)
      }

inlineDefinition :: Handle -> Hint -> Bool -> [BinderF TM.Type] -> TM.Term -> App TM.Term
inlineDefinition h m traceEnabled params e = do
  env <- liftIO $ inlineEnv h
  inlineHandle <- liftIO $ Inline.new env m traceEnabled
  let localTypeEnv = TM.insTypeEnv params (InlineHandle.localTypeEnv inlineHandle)
  Inline.inline (inlineHandle {InlineHandle.localTypeEnv}) e

inlineBinder :: Handle -> BinderF TM.Type -> App (BinderF TM.Type)
inlineBinder h (m, k, x, t) = do
  env <- liftIO $ inlineEnv h
  inlineHandle <- liftIO $ Inline.new env m False
  t' <- Inline.inlineType inlineHandle t
  return (m, k, x, t')
