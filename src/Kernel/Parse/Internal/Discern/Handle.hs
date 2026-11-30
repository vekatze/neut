module Kernel.Parse.Internal.Discern.Handle
  ( Handle (..),
    new,
    extend',
    extendType',
    extendWithoutInsert,
    extendByNominalEnv,
    extendTypeByNominalEnv,
    withSymbolOwner,
    getSymbolOwner,
    insertLocalKeys,
    lookupLocalKeys,
    insertHeadOnlyVar,
    lookupHeadOnlyVar,
  )
where

import Data.HashMap.Strict qualified as Map
import Data.IntMap.Strict qualified as IntMap
import Gensym.Handle qualified as Gensym
import Kernel.Common.CreateGlobalHandle qualified as Global
import Kernel.Common.CreateLocalHandle qualified as Local
import Kernel.Common.Handle.Global.Env qualified as Env
import Kernel.Common.Handle.Global.ModulePath qualified as ModulePath
import Kernel.Common.Handle.Global.OptimizableData qualified as OptimizableData
import Kernel.Common.Handle.Global.ParamKey qualified as ParamKey
import Kernel.Common.Handle.Global.Platform qualified as Platform
import Kernel.Common.Handle.Local.Locator qualified as Locator
import Kernel.Common.Handle.Local.SymLoc qualified as SymLoc
import Kernel.Common.Handle.Local.Tag qualified as Tag
import Kernel.Common.Handle.Local.TopCandidate qualified as TopCandidate
import Kernel.Common.Module qualified as Module
import Kernel.Parse.Internal.Handle.Alias qualified as Alias
import Kernel.Parse.Internal.Handle.NameMap qualified as NameMap
import Kernel.Parse.Internal.Handle.PreDecl qualified as PreDecl
import Kernel.Parse.Internal.Handle.Unused qualified as Unused
import Kernel.Parse.Layer
import Kernel.Parse.NominalEnv
import Kernel.Parse.Stage
import Kernel.Parse.VarDefKind
import Language.Common.BaseName qualified as BN
import Language.Common.HeadOnlyKind qualified as HOK
import Language.Common.Ident
import Language.Common.Ident.Reify qualified as Ident
import Language.RawTerm.RawTerm qualified as RT
import Logger.Hint

data Handle = Handle
  { gensymHandle :: Gensym.Handle,
    locatorHandle :: Locator.Handle,
    nameMapHandle :: NameMap.Handle,
    aliasHandle :: Alias.Handle,
    tagHandle :: Tag.Handle,
    paramKeyHandle :: ParamKey.Handle,
    symLocHandle :: SymLoc.Handle,
    topCandidateHandle :: TopCandidate.Handle,
    preDeclHandle :: PreDecl.Handle,
    optDataHandle :: OptimizableData.Handle,
    unusedHandle :: Unused.Handle,
    envHandle :: Env.Handle,
    modulePathMap :: ModulePath.ModulePathMap,
    platformHandle :: Platform.Handle,
    currentModule :: Module.Module,
    nsPath :: [BN.BaseName],
    nameEnv :: NameEnv,
    typeNameEnv :: NameEnv,
    symbolOwners :: IntMap.IntMap Ident,
    localKeys :: IntMap.IntMap RT.GeistKeys,
    headOnlyVars :: IntMap.IntMap HOK.HeadOnlyKind,
    currentLayer :: Layer,
    currentStage :: Stage
  }

new ::
  Gensym.Handle ->
  Global.Handle ->
  Local.Handle ->
  NameMap.Handle ->
  ModulePath.ModulePathMap ->
  Module.Module ->
  Handle
new gensymHandle (Global.Handle {..}) (Local.Handle {..}) nameMapHandle modulePathMap currentModule = do
  let nsPath = []
  let nameEnv = emptyNameEnv
  let typeNameEnv = emptyNameEnv
  let symbolOwners = IntMap.empty
  let localKeys = IntMap.empty
  let headOnlyVars = IntMap.empty
  let currentLayer = 0
  let currentStage = 0
  Handle {..}

extend :: Handle -> Hint -> Ident -> Layer -> Stage -> VarDefKind -> IO Handle
extend h m newVar l s k = do
  Unused.insertVariable (unusedHandle h) m newVar k
  return $ h {nameEnv = Map.insert (Ident.toText newVar) (m, newVar, l, s) (nameEnv h)}

extend' :: Handle -> Hint -> Ident -> VarDefKind -> IO Handle
extend' h m newVar k = do
  extend h m newVar (currentLayer h) (currentStage h) k

extendType' :: Handle -> Hint -> Ident -> VarDefKind -> IO Handle
extendType' h m newVar k = do
  Unused.insertVariable (unusedHandle h) m newVar k
  return $ h {typeNameEnv = Map.insert (Ident.toText newVar) (m, newVar, currentLayer h, currentStage h) (typeNameEnv h)}

extendWithoutInsert :: Handle -> Hint -> Ident -> Handle
extendWithoutInsert h m newVar = do
  h {nameEnv = Map.insert (Ident.toText newVar) (m, newVar, currentLayer h, currentStage h) (nameEnv h)}

extendByNominalEnv :: Handle -> VarDefKind -> NominalEnv -> IO Handle
extendByNominalEnv h k newNominalEnv = do
  case newNominalEnv of
    [] ->
      return h
    (_, (m, x, l, s)) : rest -> do
      h' <- extend h m x l s k
      extendByNominalEnv h' k rest

extendTypeByNominalEnv :: Handle -> VarDefKind -> NominalEnv -> IO Handle
extendTypeByNominalEnv h k newNominalEnv = do
  case newNominalEnv of
    [] ->
      return h
    (_, (m, x, _, _)) : rest -> do
      h' <- extendType' h m x k
      extendTypeByNominalEnv h' k rest

withSymbolOwner :: Handle -> Ident -> Ident -> Handle
withSymbolOwner h x owner =
  h {symbolOwners = IntMap.insert (Ident.toInt x) owner (symbolOwners h)}

getSymbolOwner :: Handle -> Ident -> Ident
getSymbolOwner h x =
  IntMap.findWithDefault x (Ident.toInt x) (symbolOwners h)

insertLocalKeys :: Handle -> Ident -> RT.GeistKeys -> Handle
insertLocalKeys h x keys =
  h {localKeys = IntMap.insert (Ident.toInt x) keys (localKeys h)}

insertHeadOnlyVar :: Handle -> Ident -> HOK.HeadOnlyKind -> Handle
insertHeadOnlyVar h x kind =
  h {headOnlyVars = IntMap.insert (Ident.toInt x) kind (headOnlyVars h)}

lookupHeadOnlyVar :: Handle -> Ident -> Maybe HOK.HeadOnlyKind
lookupHeadOnlyVar h x =
  IntMap.lookup (Ident.toInt x) (headOnlyVars h)

lookupLocalKeys :: Handle -> Ident -> Maybe RT.GeistKeys
lookupLocalKeys h x =
  IntMap.lookup (Ident.toInt x) (localKeys h)
