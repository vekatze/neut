module Kernel.Elaborate.Inline.Env
  ( Env (..),
  )
where

import Data.HashSet qualified as S
import Data.IORef
import Data.Text qualified as T
import Gensym.Handle qualified as GensymHandle
import Kernel.Common.Handle.Global.Data qualified as Data
import Kernel.Common.Handle.Global.ModulePath qualified as ModulePath
import Kernel.Common.Handle.Global.OptimizableData qualified as OptimizableData
import Kernel.Common.Handle.Local.Tag qualified as Tag
import Kernel.Common.Module qualified as Module
import Kernel.Elaborate.Inline.Handle
import Kernel.Elaborate.Trace.Render (FrameInfo)
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.StrictGlobalLocator qualified as SGL
import Language.Term.Stmt qualified as Stmt
import Language.Term.Trace qualified as TermTrace
import Logger.Hint

data Env = Env
  { gensymHandle :: GensymHandle.Handle,
    dmap :: DefMap,
    declaredExpandedSet :: S.HashSet DD.DefiniteDescription,
    typeDefMap :: TypeDefMap,
    tropeMap :: TropeMap,
    tagHandle :: Tag.Handle,
    dataHandle :: Data.Handle,
    optDataHandle :: OptimizableData.Handle,
    reductionLimit :: Int,
    instanceTable :: IORef InstanceTable,
    pendingInstanceDefs :: IORef [Stmt.Stmt],
    instanceOwner :: SGL.StrictGlobalLocator,
    mainModule :: Module.MainModule,
    modulePathMap :: ModulePath.ModulePathMap,
    traceHandle :: TermTrace.Handle,
    renderTrace :: [FrameInfo] -> Hint -> T.Text -> IO T.Text
  }
