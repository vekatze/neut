module Kernel.Lower.RefineBindings (refine) where

import Data.IntSet qualified as IntSet
import Language.Common.Ident
import Language.Common.Ident.Reify
import Language.Common.LowType (LowType)
import Language.LowComp.LowComp qualified as LC

data Demand
  = DemandReturn
  | DemandYield [Bool]

data Result = Result
  { live :: IntSet.IntSet,
    term :: LC.FinalComp,
    dispatchableScrutinee :: Maybe Ident
  }

refine :: LC.Comp -> LC.FinalComp
refine =
  term . rewriteComp DemandReturn

rewriteComp :: Demand -> LC.Comp -> Result
rewriteComp demand lowComp =
  case lowComp of
    LC.Return value ->
      Result (usedValueSet value) (LC.Return value) Nothing
    LC.ReturnVoid ->
      Result IntSet.empty LC.ReturnVoid Nothing
    LC.Let x op cont -> do
      let rest = rewriteComp demand cont
      if IntSet.member (toInt x) (live rest) || not (isDiscardable op)
        then do
          let liveAfterDef = IntSet.delete (toInt x) (live rest)
          let liveSet = IntSet.union liveAfterDef (usedOpSet op)
          Result liveSet (LC.Let x op (term rest)) Nothing
        else rest
    LC.Perform op cont -> do
      let rest = rewriteComp demand cont
      let liveSet = IntSet.union (usedOpSet op) (live rest)
      Result liveSet (LC.Perform op (term rest)) Nothing
    LC.Switch value defaultBranch branchList (LC.Join phiTargets cont) -> do
      let rest = rewriteComp demand cont
      let liveMask = map (\(x, _) -> IntSet.member (toInt x) (live rest)) phiTargets
      let phiTargets' = filterByMask liveMask phiTargets
      let rewriteBranch = rewriteComp (DemandYield liveMask)
      let fallback = rewriteBranch defaultBranch
      let cases = map (fmap rewriteBranch) branchList
      let branches = fallback : map snd cases
      let liveBeforeSwitch = deleteMany (live rest) (map fst phiTargets)
      let liveAfterTest = IntSet.unions (liveBeforeSwitch : map live branches)
      let liveSet = IntSet.union (usedValueSet value) liveAfterTest
      let switchCont = makeSwitchCont demand phiTargets' rest
      let defaultBranch' = term fallback
      let branchList' = map (fmap term) cases
      let scrutinee = case value of
            LC.VarLocal x
              | IntSet.notMember (toInt x) liveAfterTest ->
                  Just x
            _ ->
              Nothing
      Result liveSet (LC.Switch value defaultBranch' branchList' switchCont) scrutinee
    LC.TailCall mustTail value valueList ->
      Result (IntSet.union (usedValueSet value) (usedValueListSet valueList)) (LC.TailCall mustTail value valueList) Nothing
    LC.Unreachable ->
      Result IntSet.empty LC.Unreachable Nothing
    LC.Yield valueList -> do
      let values = case demand of
            DemandReturn ->
              valueList
            DemandYield liveMask ->
              filterByMask liveMask valueList
      Result (usedValueListSet values) (LC.Yield values) Nothing

makeSwitchCont :: Demand -> [(Ident, LowType)] -> Result -> LC.SwitchCont
makeSwitchCont demand phiTargets rest =
  case (demand, term rest, phiTargets) of
    (DemandYield _, LC.Yield values, _)
      | forwards phiTargets values ->
          LC.Forward
    (_, LC.Switch _ defaultBranch branchList switchCont, [(target, _)])
      | dispatchableScrutinee rest == Just target ->
          LC.Dispatch defaultBranch branchList switchCont
    _ ->
      LC.Bind phiTargets (term rest)

forwards :: [(Ident, LowType)] -> [LC.Value] -> Bool
forwards phiTargets values =
  case (phiTargets, values) of
    ([], []) ->
      True
    ((phiTarget, _) : restTargets, LC.VarLocal x : restValues) ->
      phiTarget == x && forwards restTargets restValues
    _ ->
      False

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
