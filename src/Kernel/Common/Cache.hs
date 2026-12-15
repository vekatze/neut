module Kernel.Common.Cache
  ( DefinitionCache (..),
    LowDefinitionCache (..),
    CompletionCache (..),
    LocationCache (..),
    compress,
    extend,
  )
where

import Binary.Derive (deriveBinary)
import Control.Comonad.Cofree
import Control.Monad.State.Strict
import Data.Bifunctor
import Data.IntSet qualified as IntSet
import Kernel.Common.LocalVarTree qualified as LVT
import Kernel.Common.LocationTree qualified as LT
import Kernel.Common.RawImportSummary
import Kernel.Common.TopCandidate (TopCandidate)
import Kernel.Common.TopLevelReferences (TopLevelReferences)
import Language.Common.Binder (BinderF)
import Language.Common.Opacity qualified as O
import Language.Common.StmtKind qualified as SK
import Language.Term.Compress qualified as TM
import Language.Term.Extend qualified as TM
import Language.Term.Stmt qualified as Stmt
import Language.Term.Term qualified as Term
import Language.Term.Trace qualified as TermTrace
import Logger.Log

data DefinitionCache = DefinitionCache
  { stmtList :: [Stmt.Stmt],
    instanceStmtList :: [Stmt.Stmt],
    knownTraceSiteIDs :: Maybe [IntSet.IntSet],
    remarkList :: [Log],
    topLevelReferences :: TopLevelReferences,
    countSnapshot :: Int
  }

data LowDefinitionCache = LowDefinitionCache
  { stmtList' :: [Stmt.StrippedStmt],
    instanceStmtList' :: [Stmt.StrippedStmt],
    remarkList' :: [Log],
    topLevelReferences' :: TopLevelReferences,
    countSnapshot' :: Int,
    termTraceSnapshot' :: TermTrace.Snapshot
  }

data CompletionCache = CompletionCache
  { localVarTree :: LVT.LocalVarTree,
    topCandidate :: [TopCandidate],
    rawImportSummary :: Maybe RawImportSummary
  }

newtype LocationCache = LocationCache
  { locationTree :: LT.LocationTree
  }

compress :: TermTrace.Handle -> DefinitionCache -> IO LowDefinitionCache
compress traceHandle cache = do
  let compression = (,) <$> mapM compressStmt (stmtList cache) <*> mapM compressStmt (instanceStmtList cache)
  let ((results, instanceResults), traceIDs) = runState compression IntSet.empty
  let (stmtList', siteGroups) = unzip results
  let (instanceStmtList', instanceSiteGroups) = unzip instanceResults
  termTraceSnapshot' <- TermTrace.snapshot traceHandle traceIDs (siteGroups ++ instanceSiteGroups)
  return
    LowDefinitionCache
      { stmtList',
        instanceStmtList',
        remarkList' = remarkList cache,
        topLevelReferences' = topLevelReferences cache,
        countSnapshot' = countSnapshot cache,
        termTraceSnapshot'
      }

extend :: TermTrace.Handle -> LowDefinitionCache -> IO DefinitionCache
extend traceHandle cache = do
  (remapping, siteGroups) <- TermTrace.restore traceHandle $ termTraceSnapshot' cache
  let stmtList = map (extendStmt remapping) (stmtList' cache)
  let instanceStmtList = map (extendStmt remapping) (instanceStmtList' cache)
  return
    DefinitionCache
      { stmtList,
        instanceStmtList,
        knownTraceSiteIDs = Just siteGroups,
        remarkList = remarkList' cache,
        topLevelReferences = topLevelReferences' cache,
        countSnapshot = countSnapshot' cache
      }

compressStmt :: Stmt.Stmt -> State IntSet.IntSet (Stmt.StrippedStmt, IntSet.IntSet)
compressStmt stmt = do
  case stmt of
    Stmt.StmtDefineTerm isConstLike isDestinationPassing typeAttrs stmtKind m functionName impParams expParams defaultParams codType e -> do
      let stmtKind' = TM.compressStmtKindTerm stmtKind
      let impParams' = map TM.compressBinder impParams
      defaultParams' <- mapM compressDefaultParam defaultParams
      let expParams' = map TM.compressBinder expParams
      let codType' = TM.compressType codType
      let bodyCompression =
            if O.isOpaque $ SK.toOpacityTerm stmtKind
              then TM.compressDiscardingTrace e
              else TM.compressCollect e
      let (e', bodySiteIDs) = runState bodyCompression IntSet.empty
      modify' $ IntSet.union bodySiteIDs
      return (Stmt.StmtDefineTerm isConstLike isDestinationPassing typeAttrs stmtKind' m functionName impParams' expParams' defaultParams' codType' e', bodySiteIDs)
    Stmt.StmtDefineType isConstLike stmtKind m functionName impParams expParams defaultParams codType body -> do
      let stmtKind' = TM.compressStmtKindType stmtKind
      let impParams' = map TM.compressBinder impParams
      defaultParams' <- mapM compressDefaultParam defaultParams
      let expParams' = map TM.compressBinder expParams
      let codType' = TM.compressType codType
      let body' = TM.compressType body
      return (Stmt.StmtDefineType isConstLike stmtKind' m functionName impParams' expParams' defaultParams' codType' body', IntSet.empty)
    Stmt.StmtDefineResource m attrs name resourceID unitType discarder copier resourceSize -> do
      let unitType' = TM.compressType unitType
      discarder' <- TM.compressCollect discarder
      copier' <- TM.compressCollect copier
      resourceSize' <- TM.compressCollect resourceSize
      return (Stmt.StmtDefineResource m attrs name resourceID unitType' discarder' copier' resourceSize', IntSet.empty)
    Stmt.StmtTrope m name tropeEntryList -> do
      tropeEntryList' <- mapM compressTropeEntry tropeEntryList
      return (Stmt.StmtTrope m name tropeEntryList', IntSet.empty)
    Stmt.StmtRule kind m name -> do
      return (Stmt.StmtRule kind m name, IntSet.empty)
    Stmt.StmtForeign foreignList ->
      return (Stmt.StmtForeign foreignList, IntSet.empty)
    Stmt.StmtExpose exportList ->
      return (Stmt.StmtExpose exportList, IntSet.empty)
    Stmt.StmtNamespace m name ->
      return (Stmt.StmtNamespace m name, IntSet.empty)

compressDefaultParam ::
  (BinderF Term.Type, Term.Term) ->
  State IntSet.IntSet (BinderF (Cofree Term.TypeF ()), Cofree Term.TermF ())
compressDefaultParam (binder, value) = do
  value' <- TM.compressCollect value
  return (TM.compressBinder binder, value')

extendStmt :: TermTrace.Remapping -> Stmt.StrippedStmt -> Stmt.Stmt
extendStmt remapping stmt =
  case stmt of
    Stmt.StmtDefineTerm isConstLike isDestinationPassing typeAttrs stmtKind m functionName impParams expParams defaultParams codType e -> do
      let stmtKind' = TM.extendStmtKindTerm stmtKind
      let impParams' = map TM.extendBinder impParams
      let defaultParams' = map (bimap TM.extendBinder (TM.extend remapping)) defaultParams
      let expParams' = map TM.extendBinder expParams
      let codType' = TM.extendType codType
      let e' = TM.extend remapping e
      Stmt.StmtDefineTerm isConstLike isDestinationPassing typeAttrs stmtKind' m functionName impParams' expParams' defaultParams' codType' e'
    Stmt.StmtDefineType isConstLike stmtKind m functionName impParams expParams defaultParams codType body -> do
      let stmtKind' = TM.extendStmtKindType stmtKind
      let impParams' = map TM.extendBinder impParams
      let defaultParams' = map (bimap TM.extendBinder (TM.extend remapping)) defaultParams
      let expParams' = map TM.extendBinder expParams
      let codType' = TM.extendType codType
      let body' = TM.extendType body
      Stmt.StmtDefineType isConstLike stmtKind' m functionName impParams' expParams' defaultParams' codType' body'
    Stmt.StmtDefineResource m attrs name resourceID unitType discarder copier resourceSize -> do
      let unitType' = TM.extendType unitType
      let discarder' = TM.extend remapping discarder
      let copier' = TM.extend remapping copier
      let resourceSize' = TM.extend remapping resourceSize
      Stmt.StmtDefineResource m attrs name resourceID unitType' discarder' copier' resourceSize'
    Stmt.StmtTrope m name tropeEntryList -> do
      Stmt.StmtTrope m name $ map (extendTropeEntry remapping) tropeEntryList
    Stmt.StmtRule kind m name -> do
      Stmt.StmtRule kind m name
    Stmt.StmtForeign foreignList ->
      Stmt.StmtForeign foreignList
    Stmt.StmtExpose exportList ->
      Stmt.StmtExpose exportList
    Stmt.StmtNamespace m name ->
      Stmt.StmtNamespace m name

compressTropeEntry ::
  Stmt.TropeEntryF Term.Type Term.Term ->
  State IntSet.IntSet (Stmt.TropeEntryF (Cofree Term.TypeF ()) (Cofree Term.TermF ()))
compressTropeEntry tropeEntry = do
  body' <- TM.compressCollect $ Stmt.tropeEntryBody tropeEntry
  return $
    tropeEntry
      { Stmt.tropeEntryTargetArgs = map TM.compressType $ Stmt.tropeEntryTargetArgs tropeEntry,
        Stmt.tropeEntryExpParams = map TM.compressBinder $ Stmt.tropeEntryExpParams tropeEntry,
        Stmt.tropeEntryDefaultParams = map TM.compressBinder $ Stmt.tropeEntryDefaultParams tropeEntry,
        Stmt.tropeEntryCodType = TM.compressType $ Stmt.tropeEntryCodType tropeEntry,
        Stmt.tropeEntryBody = body'
      }

extendTropeEntry ::
  TermTrace.Remapping ->
  Stmt.TropeEntryF (Cofree Term.TypeF ()) (Cofree Term.TermF ()) ->
  Stmt.TropeEntryF Term.Type Term.Term
extendTropeEntry remapping tropeEntry =
  tropeEntry
    { Stmt.tropeEntryTargetArgs = map TM.extendType $ Stmt.tropeEntryTargetArgs tropeEntry,
      Stmt.tropeEntryExpParams = map TM.extendBinder $ Stmt.tropeEntryExpParams tropeEntry,
      Stmt.tropeEntryDefaultParams = map TM.extendBinder $ Stmt.tropeEntryDefaultParams tropeEntry,
      Stmt.tropeEntryCodType = TM.extendType $ Stmt.tropeEntryCodType tropeEntry,
      Stmt.tropeEntryBody = TM.extend remapping $ Stmt.tropeEntryBody tropeEntry
    }

deriveBinary [''LowDefinitionCache, ''CompletionCache, ''LocationCache]
