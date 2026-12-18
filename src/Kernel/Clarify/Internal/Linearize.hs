{-# LANGUAGE BangPatterns #-}

module Kernel.Clarify.Internal.Linearize
  ( Handle (..),
    new,
    Ownership (..),
    Binder (..),
    owned,
    borrowed,
    linearize,
    linearizeUser,
    LetBinding (..),
    linearizeLetChain,
  )
where

import Data.IntMap.Strict qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.List (unsnoc)
import Gensym.Handle qualified as Gensym
import Kernel.Clarify.Internal.Utility qualified as Utility
import Language.Common.CreateSymbol qualified as Gensym
import Language.Common.Ident
import Language.Common.Ident.Reify
import Language.Common.LowMagic qualified as LM
import Language.Comp.Comp qualified as C

type Occurrence = Ident

type ActiveSet = IntSet.IntSet

type OccMap = IntMap.IntMap [Occurrence]

data ResourceOpMode
  = NormalResourceOp
  | ForceResourceOp

data Ownership
  = Owned
  | Borrowed

data Binder = Binder
  { binderOwnership :: Ownership,
    binderName :: Ident,
    binderType :: C.Comp
  }

owned :: (Ident, C.Comp) -> Binder
owned (binderName, binderType) =
  Binder {binderOwnership = Owned, binderName, binderType}

borrowed :: (Ident, C.Comp) -> Binder
borrowed (binderName, binderType) =
  Binder {binderOwnership = Borrowed, binderName, binderType}

data Handle = Handle
  { gensymHandle :: Gensym.Handle,
    utilityHandle :: Utility.Handle
  }

new :: Gensym.Handle -> Utility.Handle -> Handle
new gensymHandle utilityHandle = do
  Handle {..}

appendOccMaps :: OccMap -> OccMap -> OccMap
appendOccMaps =
  IntMap.unionWith (++)

linearize ::
  Handle ->
  [Binder] -> -- [x1 : t1, ..., xn : tn]  (closed chain)
  C.Comp -> -- a term that can contain non-linear occurrences of xi
  IO C.Comp -- a term that consumes every owned xi exactly once and never consumes a borrowed xi
linearize h binders e = do
  linearizeWith h NormalResourceOp binders e

linearizeUser ::
  Handle ->
  [Binder] ->
  C.Comp ->
  IO C.Comp
linearizeUser h binders e = do
  linearizeWith h ForceResourceOp binders e

linearizeWith ::
  Handle ->
  ResourceOpMode ->
  [Binder] ->
  C.Comp ->
  IO C.Comp
linearizeWith h resourceOpMode binders e = do
  let activeAll = IntSet.fromList $ map (toInt . binderName) binders
  (occMap, e') <- distinguishComp h activeAll e
  wrapBinders h resourceOpMode activeAll (reverse binders) e' occMap

data LetBinding = LetBinding
  { letBinder :: Ident,
    letBinderType :: C.Comp,
    letValue :: C.Comp
  }

linearizeLetChain :: Handle -> [LetBinding] -> C.Comp -> IO C.Comp
linearizeLetChain h chain body =
  snd <$> linearizeLetChainWith h IntSet.empty chain body

linearizeLetChainWith :: Handle -> ActiveSet -> [LetBinding] -> C.Comp -> IO (OccMap, C.Comp)
linearizeLetChainWith h activeSet chain body =
  case chain of
    [] ->
      distinguishComp h activeSet body
    LetBinding {..} : rest -> do
      (valueOccMap, value') <- distinguishComp h activeSet letValue
      (restOccMap, rest') <- linearizeLetChainWith h (IntSet.insert (toInt letBinder) activeSet) rest body
      (wrappedOccMap, wrapped) <-
        wrapBinder h ForceResourceOp activeSet (owned (letBinder, letBinderType)) rest' restOccMap
      return (appendOccMaps valueOccMap wrappedOccMap, C.UpElim letBinder value' wrapped)

wrapBinders :: Handle -> ResourceOpMode -> ActiveSet -> [Binder] -> C.Comp -> OccMap -> IO C.Comp
wrapBinders h resourceOpMode activeSet binders body bodyOccMap =
  case binders of
    [] ->
      return body
    binder : rest -> do
      let activeSet' = IntSet.delete (toInt (binderName binder)) activeSet
      (occMap', term') <- wrapBinder h resourceOpMode activeSet' binder body bodyOccMap
      wrapBinders h resourceOpMode activeSet' rest term' occMap'

wrapBinder :: Handle -> ResourceOpMode -> ActiveSet -> Binder -> C.Comp -> OccMap -> IO (OccMap, C.Comp)
wrapBinder h resourceOpMode activeSet (Binder {binderOwnership, binderName, binderType}) body bodyOccMap = do
  let restOccMap = IntMap.delete (toInt binderName) bodyOccMap
  let occurrences = IntMap.findWithDefault [] (toInt binderName) bodyOccMap
  (headerOccMap, wrapped) <-
    case binderOwnership of
      Owned ->
        consumeOwned h resourceOpMode activeSet binderName binderType occurrences body
      Borrowed ->
        insertCopies h resourceOpMode activeSet (C.VarLocal binderName) binderType occurrences body
  return (appendOccMaps headerOccMap restOccMap, wrapped)

consumeOwned ::
  Handle ->
  ResourceOpMode ->
  ActiveSet ->
  Ident ->
  C.Comp ->
  [Occurrence] ->
  C.Comp ->
  IO (OccMap, C.Comp)
consumeOwned h resourceOpMode activeSet x t occurrences body =
  case unsnoc occurrences of
    Nothing -> do
      hole <- Gensym.newIdentFromText (gensymHandle h) "unit"
      (headerOccMap, t') <- distinguishComp h activeSet t
      let forceInline = resourceOpModeToForceInline resourceOpMode
      discardUnusedVar <-
        Utility.toDiscardAppWith (utilityHandle h) forceInline (C.VarLocal x) t'
      return (headerOccMap, C.UpElim hole discardUnusedVar body)
    Just ([], z) ->
      return (IntMap.empty, C.UpElim z (C.UpIntro (C.VarLocal x)) body)
    Just (copied, moved) -> do
      localName <- Gensym.newIdentFromText (gensymHandle h) $ toText x <> "-local"
      let localVar = C.VarLocal localName
      (headerOccMap, header) <-
        insertCopies h resourceOpMode activeSet localVar t copied $
          C.UpElim moved (C.UpIntro localVar) body
      return (headerOccMap, C.UpElim localName (C.Primitive $ C.Share $ C.VarLocal x) header)

resourceOpModeToForceInline :: ResourceOpMode -> C.ForceInline
resourceOpModeToForceInline resourceOpMode =
  case resourceOpMode of
    NormalResourceOp ->
      False
    ForceResourceOp ->
      True

insertCopies ::
  Handle ->
  ResourceOpMode ->
  ActiveSet ->
  C.Value ->
  C.Comp ->
  [Occurrence] ->
  C.Comp ->
  IO (OccMap, C.Comp)
insertCopies h resourceOpMode activeSet source t occurrences body =
  case occurrences of
    [] ->
      return (IntMap.empty, body)
    z : rest -> do
      (restOccMap, body') <- insertCopies h resourceOpMode activeSet source t rest body
      (copyOccMap, t') <- distinguishComp h activeSet t
      let forceInline = resourceOpModeToForceInline resourceOpMode
      copySource <-
        Utility.toCopyAppWith (utilityHandle h) forceInline source t'
      return (appendOccMaps copyOccMap restOccMap, C.UpElim z copySource body')

distinguishComp :: Handle -> ActiveSet -> C.Comp -> IO (OccMap, C.Comp)
distinguishComp h activeSet term
  | IntSet.null activeSet =
      return (IntMap.empty, term)
  | otherwise = do
      (occMapRev, term') <- distinguishCompAcc h activeSet term IntMap.empty
      return (fmap reverse occMapRev, term')

distinguishVarAcc :: Handle -> ActiveSet -> Ident -> OccMap -> IO (OccMap, Ident)
distinguishVarAcc h activeSet x !occMap =
  if IntSet.member (toInt x) activeSet
    then do
      x' <- Gensym.newIdentFromIdent (gensymHandle h) x
      let occMap' = IntMap.insertWith (++) (toInt x) [x'] occMap
      return (occMap', x')
    else return (occMap, x)

distinguishValueAcc :: Handle -> ActiveSet -> C.Value -> OccMap -> IO (OccMap, C.Value)
distinguishValueAcc h activeSet term !occMap =
  case term of
    C.VarLocal x -> do
      (occMap', x') <- distinguishVarAcc h activeSet x occMap
      return (occMap', C.VarLocal x')
    C.SigmaIntro size ds -> do
      (occMap', ds') <- distinguishValuesAcc h activeSet ds occMap
      return (occMap', C.SigmaIntro size ds')
    _ ->
      return (occMap, term)

distinguishValuesAcc :: Handle -> ActiveSet -> [C.Value] -> OccMap -> IO (OccMap, [C.Value])
distinguishValuesAcc h activeSet ds !occMap =
  case ds of
    [] ->
      return (occMap, [])
    d : rest -> do
      (occMap1, d') <- distinguishValueAcc h activeSet d occMap
      (occMap2, rest') <- distinguishValuesAcc h activeSet rest occMap1
      return (occMap2, d' : rest')

distinguishCompAcc :: Handle -> ActiveSet -> C.Comp -> OccMap -> IO (OccMap, C.Comp)
distinguishCompAcc h activeSet term !occMap =
  case term of
    C.PiElimDownElim forceInline d ds -> do
      (occMap1, d') <- distinguishValueAcc h activeSet d occMap
      (occMap2, ds') <- distinguishValuesAcc h activeSet ds occMap1
      return (occMap2, C.PiElimDownElim forceInline d' ds')
    C.SigmaElim release slotIndex layout xs d e -> do
      (occMap1, release') <- distinguishValueAcc h activeSet release occMap
      (occMap2, d') <- distinguishValueAcc h activeSet d occMap1
      let activeSet' = removeBoundIdents activeSet xs
      if IntSet.null activeSet'
        then return (occMap2, C.SigmaElim release' slotIndex layout xs d' e)
        else do
          (occMap3, e') <- distinguishCompAcc h activeSet' e occMap2
          return (occMap3, C.SigmaElim release' slotIndex layout xs d' e')
    C.UpIntro d -> do
      (occMap', d') <- distinguishValueAcc h activeSet d occMap
      return (occMap', C.UpIntro d')
    C.UpElim x e1 e2 -> do
      (occMap1, e1') <- distinguishCompAcc h activeSet e1 occMap
      let activeSet' = IntSet.delete (toInt x) activeSet
      if IntSet.null activeSet'
        then return (occMap1, C.UpElim x e1' e2)
        else do
          (occMap2, e2') <- distinguishCompAcc h activeSet' e2 occMap1
          return (occMap2, C.UpElim x e1' e2')
    C.EnumElim fvInfo d defaultBranch branchList -> do
      (occMap1, fvInfo') <- distinguishFVInfoAcc h activeSet fvInfo occMap
      (occMap2, d') <- distinguishValueAcc h activeSet d occMap1
      let activeSet' = removeBoundInts activeSet $ map fst fvInfo
      if IntSet.null activeSet'
        then return (occMap2, C.EnumElim fvInfo' d' defaultBranch branchList)
        else do
          (occMap3, defaultBranch') <- distinguishCompAcc h activeSet' defaultBranch occMap2
          (occMap4, branchList') <- distinguishBranchListAcc h activeSet' branchList occMap3
          return (occMap4, C.EnumElim fvInfo' d' defaultBranch' branchList')
    C.DestinationReturn dest sizeComp result -> do
      (occMap1, dest') <- distinguishValueAcc h activeSet dest occMap
      (occMap2, sizeComp') <- distinguishCompAcc h activeSet sizeComp occMap1
      (occMap3, result') <- distinguishCompAcc h activeSet result occMap2
      return (occMap3, C.DestinationReturn dest' sizeComp' result')
    C.DestinationCall sizeComp f ds -> do
      (occMap1, sizeComp') <- distinguishCompAcc h activeSet sizeComp occMap
      (occMap2, f') <- distinguishValueAcc h activeSet f occMap1
      (occMap3, ds') <- distinguishValuesAcc h activeSet ds occMap2
      return (occMap3, C.DestinationCall sizeComp' f' ds')
    C.Primitive theta -> do
      (occMap', theta') <- distinguishPrimitiveAcc h activeSet theta occMap
      return (occMap', C.Primitive theta')
    C.Free x size cont -> do
      (occMap1, x') <- distinguishValueAcc h activeSet x occMap
      (occMap2, cont') <- distinguishCompAcc h activeSet cont occMap1
      return (occMap2, C.Free x' size cont')
    C.Unreachable ->
      return (occMap, term)

distinguishFVInfoAcc :: Handle -> ActiveSet -> [(Int, C.Value)] -> OccMap -> IO (OccMap, [(Int, C.Value)])
distinguishFVInfoAcc h activeSet fvInfo !occMap =
  case fvInfo of
    [] ->
      return (occMap, [])
    (i, d) : rest -> do
      (occMap1, d') <- distinguishValueAcc h activeSet d occMap
      (occMap2, rest') <- distinguishFVInfoAcc h activeSet rest occMap1
      return (occMap2, (i, d') : rest')

distinguishBranchListAcc :: Handle -> ActiveSet -> [(tag, C.Comp)] -> OccMap -> IO (OccMap, [(tag, C.Comp)])
distinguishBranchListAcc h activeSet branchList !occMap =
  case branchList of
    [] ->
      return (occMap, [])
    (tag, branch) : rest -> do
      (occMap1, branch') <- distinguishCompAcc h activeSet branch occMap
      (occMap2, rest') <- distinguishBranchListAcc h activeSet rest occMap1
      return (occMap2, (tag, branch') : rest')

distinguishPrimitiveAcc :: Handle -> ActiveSet -> C.Primitive -> OccMap -> IO (OccMap, C.Primitive)
distinguishPrimitiveAcc h activeSet term !occMap =
  case term of
    C.PrimOp op ds -> do
      (occMap', ds') <- distinguishValuesAcc h activeSet ds occMap
      return (occMap', C.PrimOp op ds')
    C.Share v -> do
      (occMap', v') <- distinguishValueAcc h activeSet v occMap
      return (occMap', C.Share v')
    C.ShiftPointer v offset -> do
      (occMap', v') <- distinguishValueAcc h activeSet v occMap
      return (occMap', C.ShiftPointer v' offset)
    C.Calloc num size -> do
      (occMap1, num') <- distinguishValueAcc h activeSet num occMap
      (occMap2, size') <- distinguishValueAcc h activeSet size occMap1
      return (occMap2, C.Calloc num' size')
    C.Alloc size -> do
      (occMap', size') <- distinguishValueAcc h activeSet size occMap
      return (occMap', C.Alloc size')
    C.AllocOpaque size -> do
      (occMap', size') <- distinguishValueAcc h activeSet size occMap
      return (occMap', C.AllocOpaque size')
    C.Realloc ptr size -> do
      (occMap1, ptr') <- distinguishValueAcc h activeSet ptr occMap
      (occMap2, size') <- distinguishValueAcc h activeSet size occMap1
      return (occMap2, C.Realloc ptr' size')
    C.Memcpy dest src size -> do
      (occMap1, dest') <- distinguishValueAcc h activeSet dest occMap
      (occMap2, src') <- distinguishValueAcc h activeSet src occMap1
      (occMap3, size') <- distinguishValueAcc h activeSet size occMap2
      return (occMap3, C.Memcpy dest' src' size')
    C.Magic magic ->
      case magic of
        LM.Cast from to value -> do
          (occMap', value') <- distinguishValueAcc h activeSet value occMap
          return (occMap', C.Magic (LM.Cast from to value'))
        LM.Store lt unit value pointer -> do
          (occMap1, value') <- distinguishValueAcc h activeSet value occMap
          (occMap2, pointer') <- distinguishValueAcc h activeSet pointer occMap1
          return (occMap2, C.Magic (LM.Store lt unit value' pointer'))
        LM.Load lt pointer -> do
          (occMap', pointer') <- distinguishValueAcc h activeSet pointer occMap
          return (occMap', C.Magic (LM.Load lt pointer'))
        LM.Shift pointer offset -> do
          (occMap1, pointer') <- distinguishValueAcc h activeSet pointer occMap
          (occMap2, offset') <- distinguishValueAcc h activeSet offset occMap1
          return (occMap2, C.Magic (LM.Shift pointer' offset'))
        LM.Alloca lt size -> do
          (occMap', size') <- distinguishValueAcc h activeSet size occMap
          return (occMap', C.Magic (LM.Alloca lt size'))
        LM.External domList cod extFunName args varArgAndTypeList -> do
          (occMap1, args') <- distinguishValuesAcc h activeSet args occMap
          (occMap2, varArgAndTypeList') <- distinguishVarArgListAcc h activeSet varArgAndTypeList occMap1
          return (occMap2, C.Magic (LM.External domList cod extFunName args' varArgAndTypeList'))
        LM.Global name lt ->
          return (occMap, C.Magic (LM.Global name lt))
        LM.OpaqueValue e -> do
          (occMap', e') <- distinguishValueAcc h activeSet e occMap
          return (occMap', C.Magic (LM.OpaqueValue e'))
        LM.CallType func arg1 arg2 arg3 -> do
          (occMap1, func') <- distinguishValueAcc h activeSet func occMap
          (occMap2, arg1') <- distinguishValueAcc h activeSet arg1 occMap1
          (occMap3, arg2') <- distinguishValueAcc h activeSet arg2 occMap2
          (occMap4, arg3') <- distinguishValueAcc h activeSet arg3 occMap3
          return (occMap4, C.Magic (LM.CallType func' arg1' arg2' arg3'))

distinguishVarArgListAcc :: Handle -> ActiveSet -> [(C.Value, t)] -> OccMap -> IO (OccMap, [(C.Value, t)])
distinguishVarArgListAcc h activeSet varArgAndTypeList !occMap =
  case varArgAndTypeList of
    [] ->
      return (occMap, [])
    (varArg, varType) : rest -> do
      (occMap1, varArg') <- distinguishValueAcc h activeSet varArg occMap
      (occMap2, rest') <- distinguishVarArgListAcc h activeSet rest occMap1
      return (occMap2, (varArg', varType) : rest')

removeBoundIdents :: ActiveSet -> [Ident] -> ActiveSet
removeBoundIdents =
  foldl (flip $ IntSet.delete . toInt)

removeBoundInts :: ActiveSet -> [Int] -> ActiveSet
removeBoundInts =
  foldl (flip IntSet.delete)
