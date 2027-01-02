module Kernel.Lower.MallocFreeCancel (mallocFreeCancel) where

import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Maybe (mapMaybe)
import Language.Common.Ident
import Language.Common.Ident.Reify
import Language.Common.LowType qualified as LT
import Language.Common.PrimNumSize (IntSize (IntSize8))
import Language.Common.PrimType qualified as PT
import Language.LowComp.LowComp qualified as LC

data Origin = Origin
  { allocIDSet :: IntSet.IntSet,
    isExhaustive :: Bool
  }

instance Semigroup Origin where
  Origin set1 exhaustive1 <> Origin set2 exhaustive2 =
    Origin {allocIDSet = IntSet.union set1 set2, isExhaustive = exhaustive1 && exhaustive2}

type RootToOrigin =
  IntMap.IntMap Origin

data Env = Env
  { varToRoot :: IntMap.IntMap Int,
    rootToOrigin :: RootToOrigin,
    phiTargetList :: [Ident]
  }

data Report = Report
  { heapAllocIDSet :: IntSet.IntSet,
    freeToAllocIDSet :: IntMap.IntMap IntSet.IntSet
  }

instance Semigroup Report where
  Report heap1 free1 <> Report heap2 free2 =
    Report {heapAllocIDSet = IntSet.union heap1 heap2, freeToAllocIDSet = IntMap.union free1 free2}

instance Monoid Report where
  mempty =
    Report {heapAllocIDSet = IntSet.empty, freeToAllocIDSet = IntMap.empty}

data Analysis = Analysis
  { analysisReport :: Report,
    analysisJoin :: Maybe RootToOrigin
  }

mallocFreeCancel :: LC.Comp -> LC.Comp
mallocFreeCancel lowComp = do
  let env = Env {varToRoot = IntMap.empty, rootToOrigin = IntMap.empty, phiTargetList = []}
  let report = analysisReport $ analyze env lowComp
  let saturated = saturateHeapAllocIDSet (IntMap.elems (freeToAllocIDSet report)) (heapAllocIDSet report)
  cancelMallocFree report {heapAllocIDSet = saturated} lowComp

analyze :: Env -> LC.Comp -> Analysis
analyze env lowComp =
  case lowComp of
    LC.Return {} ->
      Analysis (escape env) Nothing
    LC.ReturnVoid ->
      Analysis (escape env) Nothing
    LC.Let x op cont ->
      case op of
        LC.Alloc _ allocID -> do
          let origin = Origin {allocIDSet = IntSet.singleton allocID, isExhaustive = True}
          analyze env {rootToOrigin = IntMap.insert (toInt x) origin (rootToOrigin env)} cont
        _
          | Just y <- getAliasSource op ->
              analyze env {varToRoot = IntMap.insert (toInt x) (getRoot env y) (varToRoot env)} cont
          | otherwise ->
              analyze env cont
    LC.Perform op cont ->
      case op of
        LC.Free (LC.VarLocal ptr) _ freeID
          | Just origin <- IntMap.lookup (getRoot env ptr) (rootToOrigin env) -> do
              let Analysis report join = analyze env {rootToOrigin = IntMap.delete (getRoot env ptr) (rootToOrigin env)} cont
              Analysis (release freeID origin <> report) join
        _ ->
          analyze env cont
    LC.Switch _ defaultBranch ces (LC.Join phiTargets cont) -> do
      let branchEnv = env {phiTargetList = map fst phiTargets}
      let branchAnalyses = map (analyze branchEnv) (defaultBranch : map snd ces)
      let reachedJoinList = mapMaybe analysisJoin branchAnalyses
      let contEnv = env {rootToOrigin = mergeJoinList reachedJoinList}
      let Analysis contReport contJoin = analyze contEnv cont
      Analysis (mconcat (contReport : map analysisReport branchAnalyses)) (if null reachedJoinList then Nothing else contJoin)
    LC.TailCall {} ->
      Analysis (escape env) Nothing
    LC.Unreachable ->
      Analysis mempty Nothing
    LC.Yield values ->
      case (phiTargetList env, values) of
        ([target], [value]) ->
          Analysis mempty (Just $! moveToTarget env target value)
        (targets, _) -> do
          let passedRootSet = IntSet.fromList [getRoot env x | (_, LC.VarLocal x) <- zip targets values]
          let isPassed root _ = IntSet.member root passedRootSet
          let (passed, rest) = IntMap.partitionWithKey isPassed (rootToOrigin env)
          Analysis (escape env {rootToOrigin = passed}) (Just $! rest)

getRoot :: Env -> Ident -> Int
getRoot env x =
  IntMap.findWithDefault (toInt x) (toInt x) (varToRoot env)

getAliasSource :: LC.Op -> Maybe Ident
getAliasSource op =
  case op of
    LC.Bitcast (LC.VarLocal y) from to
      | from == to ->
          Just y
    LC.PointerToInt (LC.VarLocal y) _ ->
      Just y
    LC.IntToPointer (LC.VarLocal y) _ ->
      Just y
    _ ->
      Nothing

escape :: Env -> Report
escape env =
  mempty {heapAllocIDSet = IntSet.unions $ map allocIDSet $ IntMap.elems $ rootToOrigin env}

release :: LC.FreeID -> Origin -> Report
release freeID origin =
  if isExhaustive origin
    then mempty {freeToAllocIDSet = IntMap.singleton freeID (allocIDSet origin)}
    else mempty {heapAllocIDSet = allocIDSet origin}

moveToTarget :: Env -> Ident -> LC.Value -> RootToOrigin
moveToTarget env target value =
  case value of
    LC.VarLocal x
      | Just origin <- IntMap.lookup (getRoot env x) (rootToOrigin env) ->
          IntMap.insert (toInt target) origin $ IntMap.delete (getRoot env x) (rootToOrigin env)
    _ ->
      IntMap.insert (toInt target) (Origin {allocIDSet = IntSet.empty, isExhaustive = False}) (rootToOrigin env)

mergeJoinList :: [RootToOrigin] -> RootToOrigin
mergeJoinList joinList =
  IntMap.filter hasAllocID $ IntMap.unionsWith (<>) joinList

hasAllocID :: Origin -> Bool
hasAllocID origin =
  not $ IntSet.null $ allocIDSet origin

saturateHeapAllocIDSet :: [IntSet.IntSet] -> IntSet.IntSet -> IntSet.IntSet
saturateHeapAllocIDSet freeAllocIDSetList current = do
  let next = IntSet.unions $ current : filter (not . IntSet.disjoint current) freeAllocIDSetList
  if next == current
    then current
    else saturateHeapAllocIDSet freeAllocIDSetList next

cancelMallocFree :: Report -> LC.Comp -> LC.Comp
cancelMallocFree report lowComp =
  case lowComp of
    LC.Return {} ->
      lowComp
    LC.ReturnVoid ->
      lowComp
    LC.Let x op cont -> do
      let cont' = cancelMallocFree report cont
      case op of
        LC.Alloc size allocID
          | IntSet.notMember allocID (heapAllocIDSet report) -> do
              let stackAllocInfo =
                    LC.StackAllocInfo
                      { stackSlotID = allocID,
                        stackElemType = LT.PrimNum $ PT.Int IntSize8,
                        stackSize = size
                      }
              LC.Let x (LC.StackAlloc stackAllocInfo) $
                LC.Perform (LC.StackLifetimeStart allocID) cont'
        _ ->
          LC.Let x op cont'
    LC.Perform op cont -> do
      let cont' = cancelMallocFree report cont
      case op of
        LC.Free _ _ freeID
          | Just freedAllocIDSet <- IntMap.lookup freeID (freeToAllocIDSet report),
            IntSet.disjoint freedAllocIDSet (heapAllocIDSet report) ->
              foldr (LC.Perform . LC.StackLifetimeEnd) cont' (IntSet.toAscList freedAllocIDSet)
        _ ->
          LC.Perform op cont'
    LC.Switch d defaultBranch ces (LC.Join phiTargets cont) -> do
      let defaultBranch' = cancelMallocFree report defaultBranch
      let (cs, es) = unzip ces
      let es' = map (cancelMallocFree report) es
      let cont' = cancelMallocFree report cont
      LC.Switch d defaultBranch' (zip cs es') (LC.Join phiTargets cont')
    LC.TailCall {} ->
      lowComp
    LC.Unreachable ->
      lowComp
    LC.Yield {} ->
      lowComp
