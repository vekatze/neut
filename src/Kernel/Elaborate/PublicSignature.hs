module Kernel.Elaborate.PublicSignature
  ( checkGeist,
    checkStmt,
    checkTropeEntry,
  )
where

import App.App (App)
import App.Run (raiseError)
import Control.Comonad.Cofree
import Control.Monad
import Control.Monad.IO.Class
import Data.HashMap.Strict qualified as Map
import Data.IORef
import Data.Set qualified as S
import Kernel.Common.CreateGlobalHandle qualified as Global
import Kernel.Common.Handle.Global.ModulePath qualified as ModulePath
import Kernel.Common.Module qualified as Module
import Language.Common.Availability qualified as AV
import Language.Common.Binder
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.Geist qualified as G
import Language.Common.ModuleID qualified as MID
import Language.Common.StmtKind qualified as SK
import Language.Term.Stmt qualified as Stmt
import Language.Term.Term qualified as TM
import Logger.Hint

checkStmt :: Global.Handle -> Module.Module -> Stmt.Stmt -> App ()
checkStmt globalHandle currentModule stmt =
  case stmt of
    Stmt.StmtDefineTerm _ _ _ _ _ name impParams expParams defaultParams codType _ -> do
      let binderList = impParams ++ expParams ++ map fst defaultParams
      checkSignatureTypeList globalHandle currentModule name $ collectBinderTypes binderList ++ [codType]
    Stmt.StmtDefineType _ stmtKind _ name impParams expParams defaultParams codType body -> do
      let binderList = impParams ++ expParams ++ map fst defaultParams
      checkSignatureTypeList globalHandle currentModule name $
        collectBinderTypes binderList ++ [codType] ++ collectTypeBody stmtKind body
    Stmt.StmtDefineResource {} ->
      return ()
    Stmt.StmtTrope {} ->
      return ()
    Stmt.StmtRule {} ->
      return ()
    Stmt.StmtForeign _ ->
      return ()
    Stmt.StmtExpose {} ->
      return ()
    Stmt.StmtNamespace {} ->
      return ()

checkGeist :: Global.Handle -> Module.Module -> G.Geist TM.Type -> App ()
checkGeist globalHandle currentModule geist = do
  checkSignatureTypeList globalHandle currentModule (G.name geist) $
    collectBinderTypes (G.impParams geist ++ G.expParams geist ++ G.defaultParams geist)
      ++ [G.cod geist]

checkTropeEntry :: Global.Handle -> Module.Module -> DD.DefiniteDescription -> Stmt.TropeEntry -> App ()
checkTropeEntry globalHandle currentModule name tropeEntry =
  checkSignatureTypeList globalHandle currentModule name $
    Stmt.tropeEntryTargetArgs tropeEntry
      ++ collectBinderTypes (Stmt.tropeEntryExpParams tropeEntry ++ Stmt.tropeEntryDefaultParams tropeEntry)
      ++ [Stmt.tropeEntryCodType tropeEntry]

collectTypeBody :: SK.StmtKindType TM.Type -> TM.Type -> [TM.Type]
collectTypeBody stmtKind body =
  case stmtKind of
    SK.Alias ->
      [body]
    SK.Data {} ->
      []

collectBinderTypes :: [BinderF TM.Type] -> [TM.Type]
collectBinderTypes binderList =
  flip map binderList $ \(_, _, _, t) -> t

checkSignatureTypeList :: Global.Handle -> Module.Module -> DD.DefiniteDescription -> [TM.Type] -> App ()
checkSignatureTypeList globalHandle currentModule ownerName typeList = do
  unless (DD.isCompilerGenerated ownerName) $
    forM_ (concatMap collectTypeDDs typeList) $ \(m, depName) -> do
      unless (AV.allowsAsSignatureDependency ownerName depName) $
        raiseSignatureVisibilityError globalHandle m ownerName depName
      isReachable <- isPubliclyReachableFrom globalHandle m currentModule depName
      unless isReachable $
        raiseSignatureVisibilityError globalHandle m ownerName depName

isPubliclyReachableFrom ::
  Global.Handle ->
  Hint ->
  Module.Module ->
  DD.DefiniteDescription ->
  App Bool
isPubliclyReachableFrom globalHandle m ownerModule depName = do
  let (depModuleID, _) = DD.unconsDD depName
  isPubliclyReachable globalHandle m ownerModule depModuleID

isPubliclyReachable ::
  Global.Handle ->
  Hint ->
  Module.Module ->
  MID.ModuleID ->
  App Bool
isPubliclyReachable globalHandle m ownerModule targetModuleID = do
  let ownerModuleID = Module.moduleID ownerModule
  if targetModuleID == ownerModuleID || targetModuleID == MID.Base
    then return True
    else do
      reachabilityMap <- liftIO $ readIORef (Global.publicModuleReachabilityRef globalHandle)
      case Map.lookup ownerModuleID reachabilityMap of
        Just reachableModuleSet ->
          return $ S.member targetModuleID reachableModuleSet
        Nothing ->
          raiseError m $
            "No public reachability information is registered for module `"
              <> MID.reify ownerModuleID
              <> "`"

collectTypeDDs :: TM.Type -> [(Hint, DD.DefiniteDescription)]
collectTypeDDs typ =
  case typ of
    _ :< TM.Tau ->
      []
    _ :< TM.TyVar {} ->
      []
    m :< TM.TyVarGlobal _ name ->
      [(m, name)]
    _ :< TM.TyApp t args ->
      concatMap collectTypeDDs (t : args)
    _ :< TM.Pi _ _ impParams expParams defaultParams codType ->
      concatMap collectTypeDDs $
        collectBinderTypes (impParams ++ expParams ++ defaultParams) ++ [codType]
    m :< TM.Data _ name args ->
      (m, name) : concatMap collectTypeDDs args
    _ :< TM.Box t ->
      collectTypeDDs t
    _ :< TM.BoxNoema t ->
      collectTypeDDs t
    _ :< TM.Embed t ->
      collectTypeDDs t
    _ :< TM.Code _ t ->
      collectTypeDDs t
    _ :< TM.PrimType {} ->
      []
    _ :< TM.Void ->
      []
    m :< TM.Resource name _ ->
      [(m, name)]

raiseSignatureVisibilityError ::
  Global.Handle ->
  Hint ->
  DD.DefiniteDescription ->
  DD.DefiniteDescription ->
  App a
raiseSignatureVisibilityError globalHandle m ownerName depName = do
  modulePathMap <- liftIO $ ModulePath.get $ Global.modulePathHandle globalHandle
  let ownerName' = ModulePath.renderDD modulePathMap ownerName
  let depName' = ModulePath.renderDD modulePathMap depName
  raiseError m $
    "`"
      <> ownerName'
      <> "` is more public than `"
      <> depName'
      <> "`"
