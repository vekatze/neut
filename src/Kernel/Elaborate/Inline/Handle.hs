module Kernel.Elaborate.Inline.Handle
  ( DefMap,
    Definitions (..),
    TypeDefMap,
    InstanceTable,
    InstanceKey (..),
    Handle (..),
    TemplateDef (..),
    LocalDef (..),
    TropeMap,
    Normal (..),
    Pending (..),
    Instantiation (..),
    PendingTerm (..),
    DefaultOwner (..),
    lookupLocalType,
  )
where

import Data.HashMap.Strict qualified as Map
import Data.HashSet qualified as S
import Data.IORef
import Data.IntMap qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as OrdMap
import Data.Set qualified as OrdSet
import Data.Text qualified as T
import Gensym.Handle qualified as GensymHandle
import Kernel.Common.Handle.Global.Data qualified as Data
import Kernel.Common.Handle.Global.Def (DefInfo, DefKind)
import Kernel.Common.Handle.Global.ModulePath qualified as ModulePath
import Kernel.Common.Handle.Global.OptimizableData qualified as OptimizableData
import Kernel.Common.Handle.Global.TypeDef qualified as TypeDef
import Kernel.Common.Handle.Local.Tag qualified as Tag
import Kernel.Common.Module qualified as Module
import Kernel.Elaborate.Trace.Render (FrameInfo)
import Language.Common.Attr.Lam qualified as AttrL
import Language.Common.Binder
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.Ident (Ident)
import Language.Common.Ident.Reify qualified as Ident
import Language.Common.LocalDefKind qualified as LDK
import Language.Common.StrictGlobalLocator qualified as SGL
import Language.Common.VarKind qualified as VK
import Language.Term.Stmt qualified as Stmt
import Language.Term.Subst qualified as Subst
import Language.Term.Term qualified as TM
import Language.Term.Trace qualified as TermTrace
import Language.Term.TypeKey (TypeKey)
import Logger.Hint

data Normal = Normal
  { normalTerm :: TM.Term,
    isNormalValue :: Bool
  }

data Pending a = Pending
  { pendingSerial :: Int,
    pendingEntry :: a
  }

data PendingTerm
  = Normalized Normal
  | RenamedTerm Ident
  | Cursor Ident

newtype Instantiation = Instantiation
  { traceRemapping :: Maybe TermTrace.Remapping
  }

data TemplateDef = TemplateDef
  { templateName :: DD.DefiniteDescription,
    templateImpParams :: [BinderF TM.Type],
    templateExpParams :: [BinderF TM.Type],
    templateDefaultParams :: [(BinderF TM.Type, TM.Term)],
    templateBody :: TM.Term,
    templateCodType :: TM.Type,
    templateCapturedVars :: [BinderF TM.Type],
    templateCapturedTypeVars :: [Ident]
  }

data LocalDef = LocalDef
  { localDefHint :: Hint,
    localDefKind :: LDK.LocalDefKind,
    localDefAttr :: AttrL.Attr TM.Type,
    localDefBinder :: BinderF TM.Type,
    localDefImpParams :: [BinderF TM.Type],
    localDefExpParams :: [BinderF TM.Type],
    localDefDefaultParams :: [(BinderF TM.Type, TM.Term)],
    localDefBody :: TM.Term
  }

data Definitions = Definitions
  { dmap :: DefMap,
    declaredExpandedSet :: S.HashSet DD.DefiniteDescription
  }

type DefMap =
  Map.HashMap DD.DefiniteDescription DefInfo

type TypeDefMap =
  TypeDef.TypeDefMap

type TropeMap =
  Map.HashMap DD.DefiniteDescription [Stmt.TropeEntry]

data InstanceKey = InstanceKey
  { instanceTypeKeys :: [TypeKey],
    instanceVarKeys :: [(TypeKey, OrdSet.Set VK.TypeAttr)],
    instanceTropeKey :: [DD.DefiniteDescription]
  }
  deriving (Eq, Ord)

type InstanceTable =
  Map.HashMap DD.DefiniteDescription (OrdMap.Map InstanceKey DD.DefiniteDescription)

data Handle = Handle
  { substHandle :: Subst.Handle,
    definitions :: Definitions,
    localTemplateMap :: IORef (Map.HashMap DD.DefiniteDescription TemplateDef),
    localDefMap :: IORef (IntMap.IntMap LocalDef),
    floatedLocalDefs :: IORef [LocalDef],
    typeDefMap :: TypeDefMap,
    tropeMap :: TropeMap,
    tagHandle :: Tag.Handle,
    dataHandle :: Data.Handle,
    optDataHandle :: OptimizableData.Handle,
    reductionLimit :: Int,
    currentStepRef :: IORef Int,
    rootHint :: Hint,
    instanceTable :: IORef InstanceTable,
    pendingInstanceDefs :: IORef [Stmt.Stmt],
    instanceOwner :: SGL.StrictGlobalLocator,
    traceEnabled :: Bool,
    macroCallStack :: IORef [(DD.DefiniteDescription, DefKind, Hint)],
    gensymHandle :: GensymHandle.Handle,
    currentStage :: Int,
    isInsideBoundaryUnquote :: Bool,
    activeTropeEntries :: IntMap.IntMap [Stmt.TropeEntry],
    pendingTerms :: IntMap.IntMap (Pending PendingTerm),
    pendingTypes :: IntMap.IntMap (Pending Subst.TypeEntry),
    nextPendingSerial :: Int,
    instantiation :: Maybe Instantiation,
    usedPendingSerialRef :: IORef Int,
    emittedBinders :: IORef IntSet.IntSet,
    mainModule :: Module.MainModule,
    modulePathMap :: ModulePath.ModulePathMap,
    traceHandle :: TermTrace.Handle,
    localTypeEnv :: TM.TypeEnv,
    localTypeAttrs :: IntMap.IntMap (OrdSet.Set VK.TypeAttr),
    renderTrace :: [FrameInfo] -> Hint -> T.Text -> IO T.Text,
    expandingDefaults :: OrdSet.Set DefaultOwner
  }

data DefaultOwner
  = GlobalOwner DD.DefiniteDescription
  | LocalOwner Int
  deriving (Eq, Ord)

lookupLocalType :: Handle -> Ident -> IO (Maybe TM.Type)
lookupLocalType h x =
  case IntMap.lookup (Ident.toInt x) (localTypeEnv h) of
    Just t ->
      return $ Just t
    Nothing -> do
      localDefs <- readIORef (localDefMap h)
      return $ (\(_, _, _, t) -> t) . localDefBinder <$> IntMap.lookup (Ident.toInt x) localDefs
