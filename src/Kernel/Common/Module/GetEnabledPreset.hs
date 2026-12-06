module Kernel.Common.Module.GetEnabledPreset
  ( Handle,
    new,
    getEnabledPreset,
  )
where

import App.App (App)
import Data.Bifunctor (second)
import Data.HashMap.Strict qualified as Map
import Data.Text qualified as T
import Kernel.Common.CreateGlobalHandle qualified as Global
import Kernel.Common.Module
import Kernel.Common.Module.GetDependency qualified as GetDependency
import Language.Common.BaseName qualified as BN
import Language.Common.ModuleAlias qualified as MA

newtype Handle = Handle
  { getDependencyHandle :: GetDependency.Handle
  }

new :: Global.Handle -> Handle
new (Global.Handle {..}) = do
  let getDependencyHandle = GetDependency.new moduleHandle antecedentHandle
  Handle {..}

getEnabledPreset :: Handle -> Module -> App [(T.Text, [BN.BaseName])]
getEnabledPreset h someModule = do
  dependencies <- GetDependency.getAllDependencies (getDependencyHandle h) someModule
  let aliasPresetInfo = map getAllTopCandidate' dependencies
  let aliasList = getAliasListWithEnabledPresets someModule
  let aliasPresetMap = constructAliasPresetMap aliasPresetInfo
  return $ concat $ flip map aliasList $ \alias -> do
    let alias' = MA.reify alias
    case Map.lookup alias' aliasPresetMap of
      Nothing ->
        []
      Just presetMap ->
        reifyPresetMap (MA.reify alias) presetMap

constructAliasPresetMap :: [(T.Text, Module)] -> AliasPresetMap
constructAliasPresetMap =
  Map.fromList . map (second modulePresetMap)

getAllTopCandidate' :: (MA.ModuleAlias, Module) -> (T.Text, Module)
getAllTopCandidate' (alias, candModule) = do
  (MA.reify alias, candModule)
