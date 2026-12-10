module Kernel.Elaborate.Trace (renderFailureTrace) where

import Data.HashMap.Strict qualified as Map
import Data.Text qualified as T
import Kernel.Common.CreateGlobalHandle qualified as Global
import Kernel.Common.Handle.Global.Env qualified as Env
import Kernel.Common.Handle.Global.Module qualified as GlobalModule
import Kernel.Common.Handle.Global.ModulePath qualified as ModulePath
import Kernel.Common.Module qualified as Module
import Kernel.Elaborate.Handle qualified as ElaborateHandle
import Kernel.Elaborate.Trace.Render
import Language.Term.Trace qualified as TermTrace
import Language.Term.TraceSites qualified as TraceSites
import Logger.Hint

renderFailureTrace :: ElaborateHandle.Handle -> T.Text -> Hint -> TraceSites.Blocker -> IO T.Text
renderFailureTrace h headLabel bodyHint blocker = do
  blockerPath <- TermTrace.resolve (getTermTraceHandle h) (TraceSites.blockerTraceID blocker)
  frameInfos <- collectFrameInfos (getTermTraceHandle h) $ TermTrace.frames blockerPath
  let blockerHint = maybe bodyHint savedToHint $ TermTrace.sourceSite blockerPath
  let blockerLabel = TraceSites.describeTraceBlocker blocker
  let steps = buildSteps headLabel frameInfos blockerHint blockerLabel
  let moduleDir = T.pack $ Env.getMainModuleDir (ElaborateHandle.envHandle h)
  modulePathMap <- ModulePath.get $ Global.modulePathHandle (ElaborateHandle.globalHandle h)
  moduleCacheMap <- GlobalModule.getModuleCacheMap $ Global.moduleHandle (ElaborateHandle.globalHandle h)
  let mainModule = Module.extractModule $ Env.getMainModule $ ElaborateHandle.envHandle h
  let modules = mainModule : Map.elems moduleCacheMap
  renderSourceTrace moduleDir modulePathMap modules steps

getTermTraceHandle :: ElaborateHandle.Handle -> TermTrace.Handle
getTermTraceHandle h =
  Global.termTraceHandle $ ElaborateHandle.globalHandle h
