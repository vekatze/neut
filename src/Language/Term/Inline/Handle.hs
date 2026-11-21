module Language.Term.Inline.Handle
  ( DefMap,
    Definitions (..),
    TypeDefMap,
    InstanceTable,
    InstanceKey (..),
    Handle (..),
    DefInfo (..),
    DefKind (..),
    TropeMap,
    Normal (..),
    TropeDepth,
    Pending (..),
    Instantiation (..),
    PendingTerm (..),
  )
where

import Data.HashMap.Strict qualified as Map
import Data.HashSet qualified as S
import Data.IORef
import Data.IntMap qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as OrdMap
import Data.Set qualified as OrdSet
import Gensym.Handle qualified as GensymHandle
import Kernel.Common.Handle.Global.Data qualified as Data
import Kernel.Common.Handle.Global.ModulePath qualified as ModulePath
import Kernel.Common.Handle.Global.OptimizableData qualified as OptimizableData
import Kernel.Common.Handle.Local.Tag qualified as Tag
import Kernel.Common.Module qualified as Module
import Kernel.Elaborate.Internal.Handle.TypeDef qualified as TypeDef
import Language.Common.Binder
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.Ident (Ident)
import Language.Common.StrictGlobalLocator qualified as SGL
import Language.Common.VarKind qualified as VK
import Language.Term.Stmt qualified as Stmt
import Language.Term.Subst qualified as Subst
import Language.Term.Term qualified as TM
import Language.Term.Trace qualified as Trace
import Language.Term.TypeKey (TypeKey)
import Logger.Hint

data Normal = Normal
  { normalTerm :: TM.Term,
    isNormalValue :: Bool
  }

type TropeDepth =
  Int

data Pending a = Pending
  { pendingSerial :: Int,
    pendingEntry :: a
  }

data PendingTerm
  = Normalized TropeDepth Normal
  | RenamedTerm Ident

newtype Instantiation = Instantiation
  { traceRemapping :: Maybe Trace.Remapping
  }

data DefKind
  = NoInline
  | Inline
  | Macro
  | MacroInline
  | ConstantMeta
  | DataIntro
  deriving (Eq, Show)

data DefInfo = DefInfo
  { defImpParams :: [BinderF TM.Type],
    defExpParams :: [BinderF TM.Type],
    defDefaultParams :: [(BinderF TM.Type, TM.Term)],
    defBody :: TM.Term,
    codType :: TM.Type,
    defKind :: DefKind,
    traceSiteIDs :: IntSet.IntSet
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
  Map.HashMap DD.DefiniteDescription [Stmt.DefineMeta]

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
    localMetaDefMap :: IORef (Map.HashMap DD.DefiniteDescription DefInfo),
    typeDefMap :: TypeDefMap,
    tropeMap :: TropeMap,
    tagHandle :: Tag.Handle,
    dataHandle :: Data.Handle,
    optDataHandle :: OptimizableData.Handle,
    reductionLimit :: Int,
    currentStepRef :: IORef Int,
    location :: Hint,
    instanceTable :: IORef InstanceTable,
    pendingInstanceDefs :: IORef [Stmt.Stmt],
    instanceOwner :: SGL.StrictGlobalLocator,
    traceEnabled :: Bool,
    macroCallStack :: IORef [(DD.DefiniteDescription, DefKind, Hint)],
    gensymHandle :: GensymHandle.Handle,
    currentStage :: Int,
    initialStage :: Int,
    localMetaMemo :: OrdMap.Map (DD.DefiniteDescription, [TypeKey], [Ident]) Ident,
    activeDefineMetaList :: [Stmt.DefineMeta],
    pendingTerms :: IntMap.IntMap (Pending PendingTerm),
    pendingTypes :: IntMap.IntMap (Pending Subst.TypeEntry),
    nextPendingSerial :: Int,
    instantiation :: Maybe Instantiation,
    usedPendingSerialRef :: IORef Int,
    emittedBinders :: IORef IntSet.IntSet,
    mainModule :: Module.MainModule,
    modulePathMap :: ModulePath.ModulePathMap,
    traceHandle :: Trace.Handle,
    localTypeEnv :: TM.TypeEnv,
    localTypeAttrs :: IntMap.IntMap (OrdSet.Set VK.TypeAttr)
  }
