module Kernel.Lower.DeadLetElim (deadLetElim) where

import Data.IntSet qualified as IntSet
import Language.Common.Ident
import Language.Common.Ident.Reify
import Language.LowComp.LowComp qualified as LC

data Demand
  = DemandReturn
  | DemandYield [Bool]

deadLetElim :: LC.Comp -> LC.FinalComp
deadLetElim lowComp =
  snd $ rewriteComp DemandReturn lowComp

rewriteComp :: Demand -> LC.Comp -> (IntSet.IntSet, LC.FinalComp)
rewriteComp demand lowComp =
  case lowComp of
    LC.Return value ->
      (usedValueSet value, LC.Return value)
    LC.ReturnVoid ->
      (IntSet.empty, LC.ReturnVoid)
    LC.Let x op cont -> do
      let (liveCont, cont') = rewriteComp demand cont
      let liveAfterDef = IntSet.delete (toInt x) liveCont
      if IntSet.member (toInt x) liveCont || not (isDiscardable op)
        then do
          let liveSet = IntSet.union liveAfterDef (usedOpSet op)
          (liveSet, LC.Let x op cont')
        else do
          (liveAfterDef, cont')
    LC.Perform op cont -> do
      let (liveCont, cont') = rewriteComp demand cont
      let liveSet = IntSet.union (usedOpSet op) liveCont
      (liveSet, LC.Perform op cont')
    LC.Switch value defaultBranch branchList (LC.Join phiTargets cont) -> do
      let (liveCont, cont') = rewriteComp demand cont
      let liveMask = map (\(phiTarget, _) -> IntSet.member (toInt phiTarget) liveCont) phiTargets
      let phiTargets' = filterByMask liveMask phiTargets
      let branchDemand = DemandYield liveMask
      let (liveDefault, defaultBranch') = rewriteComp branchDemand defaultBranch
      let (caseTags, caseBranches) = unzip branchList
      let rewrittenBranchList = map (rewriteComp branchDemand) caseBranches
      let liveCaseList = map fst rewrittenBranchList
      let caseBranches' = map snd rewrittenBranchList
      let liveBeforeSwitch = deleteMany liveCont (map fst phiTargets)
      let liveSet =
            IntSet.unions $
              usedValueSet value : liveBeforeSwitch : liveDefault : liveCaseList
      (liveSet, LC.Switch value defaultBranch' (zip caseTags caseBranches') (LC.Bind phiTargets' cont'))
    LC.TailCall mustTail value valueList ->
      (IntSet.unions $ usedValueSet value : map usedValueSet valueList, LC.TailCall mustTail value valueList)
    LC.Unreachable ->
      (IntSet.empty, LC.Unreachable)
    LC.Yield valueList ->
      case demand of
        DemandReturn ->
          (usedValueListSet valueList, LC.Yield valueList)
        DemandYield liveMask -> do
          let valueList' = filterByMask liveMask valueList
          (usedValueListSet valueList', LC.Yield valueList')

isDiscardable :: LC.Op -> Bool
isDiscardable op =
  case op of
    LC.GetElementPtr {} ->
      True
    LC.Bitcast {} ->
      True
    LC.IntToPointer {} ->
      True
    LC.PointerToInt {} ->
      True
    LC.Load {} ->
      True
    LC.StackAlloc {} ->
      True
    LC.Calloc {} ->
      True
    LC.Alloc {} ->
      True
    LC.AllocOpaque {} ->
      True
    LC.PrimOp {} ->
      True
    LC.Call isPure _ _ ->
      isPure
    _ ->
      False

usedOpSet :: LC.Op -> IntSet.IntSet
usedOpSet =
  LC.foldOpValues usedValueSet

usedValueListSet :: [LC.Value] -> IntSet.IntSet
usedValueListSet =
  IntSet.unions . map usedValueSet

usedValueSet :: LC.Value -> IntSet.IntSet
usedValueSet value =
  case value of
    LC.VarLocal x ->
      IntSet.singleton (toInt x)
    _ ->
      IntSet.empty

deleteMany :: IntSet.IntSet -> [Ident] -> IntSet.IntSet
deleteMany =
  foldl (\acc x -> IntSet.delete (toInt x) acc)

filterByMask :: [Bool] -> [a] -> [a]
filterByMask mask xs =
  [x | (keep, x) <- zip mask xs, keep]
