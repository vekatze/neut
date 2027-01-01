module Kernel.Emit.Internal.LowComp
  ( Handle,
    new,
    emitLowComp,
  )
where

import Control.Monad
import Control.Monad.IO.Class
import Data.ByteString.Builder
import Data.IORef
import Data.IntMap qualified as IntMap
import Data.List (transpose)
import Data.Maybe (mapMaybe)
import Data.Text qualified as T
import Gensym.Handle qualified as Gensym
import Kernel.Common.Allocator (AllocatorSpec)
import Kernel.Common.CreateGlobalHandle qualified as Global
import Kernel.Common.Handle.Global.Platform qualified as Platform
import Kernel.Emit.Builder
import Kernel.Emit.LowOp qualified as EmitOp
import Kernel.Emit.LowType
import Kernel.Emit.LowValue
import Language.Common.CreateSymbol qualified as Gensym
import Language.Common.DataSize qualified as DS
import Language.Common.Ident
import Language.Common.Ident.Reify
import Language.Common.Ident.Reify qualified as Ident
import Language.Common.LowType qualified as LT
import Language.LowComp.LowComp qualified as LC

type Label =
  Ident

data Handle = Handle
  { gensymHandle :: Gensym.Handle,
    emitOpHandle :: EmitOp.Handle,
    dataSize :: DS.DataSize,
    retType :: Builder,
    currentLabel :: Maybe Label,
    goalLabel :: Maybe Label,
    labelMapRef :: IORef (IntMap.IntMap Ident)
  }

data SwitchLabels = SwitchLabels
  { caseLabels :: [Label],
    defaultLabel :: Label,
    joinLabel :: Label
  }

new :: Gensym.Handle -> Global.Handle -> Builder -> AllocatorSpec -> IO Handle
new gensymHandle globalHandle retType allocatorSpec = do
  let currentLabel = Nothing
  let goalLabel = Nothing
  labelMapRef <- liftIO $ newIORef IntMap.empty
  let dataSize = Platform.getDataSize (Global.platformHandle globalHandle)
  let emitOpHandle = EmitOp.new dataSize allocatorSpec
  return $ Handle {..}

emitLowComp :: Handle -> LC.Comp -> IO [Builder]
emitLowComp h lowComp =
  case lowComp of
    LC.Return d -> do
      case goalLabel h of
        Nothing ->
          return $ emitOp $ unwordsL ["ret", retType h, emitValue (dataSize h) d]
        Just label ->
          return $ emitJump label
    LC.ReturnVoid -> do
      case goalLabel h of
        Nothing ->
          return $ emitOp "ret void"
        Just label ->
          return $ emitJump label
    LC.Phi _ -> do
      case goalLabel h of
        Nothing ->
          error $ "compiler bug: no goal label is found for the block `" <> show (currentLabel h) <> "`"
        Just label ->
          return $ emitJump label
    LC.TailCall mustTail f args -> do
      let tailMarker = if mustTail then "musttail call fastcc" else "tail call fastcc"
      tmp <- Gensym.newIdentFromText (gensymHandle h) "tmp"
      let op =
            emitOp $
              unwordsL
                [ emitValue (dataSize h) (LC.VarLocal tmp),
                  "=",
                  tailMarker,
                  emitInternalReturnType LT.slotLowType,
                  emitValue (dataSize h) f <> showInternalArgs (dataSize h) (map (LT.slotLowType,) args)
                ]
      ret <- emitLowComp (h {goalLabel = Nothing}) $ LC.Return (LC.VarLocal tmp)
      return $ op <> ret
    LC.Switch d defaultBranch branchList phiTargets cont -> do
      labels <- newSwitchLabels (gensymHandle h) (length branchList)
      let switchOp =
            emitOp $
              unwordsL
                [ "switch",
                  emitLowType LT.slotLowType,
                  emitValue (dataSize h) d <> ",",
                  "label",
                  emitIdentAsLabelVar (defaultLabel labels),
                  showBranchList $ zip (map fst branchList) (caseLabels labels)
                ]
      blocks <- emitSwitchBlocks h labels defaultBranch (map snd branchList) phiTargets cont
      return $ switchOp <> blocks
    LC.Perform op cont -> do
      let lowOp = emitLowOp (emitOpHandle h) "" op
      a <- emitLowComp h cont
      return $ lowOp <> a
    LC.Let x op cont -> do
      let lowOp = emitLowOp (emitOpHandle h) (emitValue (dataSize h) (LC.VarLocal x) <> " = ") op
      a <- emitLowComp h cont
      return $ lowOp <> a
    LC.Unreachable -> do
      return $ emitOp "unreachable"

emitSwitchBlocks :: Handle -> SwitchLabels -> LC.Comp -> [LC.Comp] -> [(Ident, LT.LowType)] -> LC.Comp -> IO [Builder]
emitSwitchBlocks h labels defaultBranch caseBranches phiTargets cont = do
  let labeledBranches = zip (caseLabels labels) caseBranches ++ [(defaultLabel labels, defaultBranch)]
  case currentLabel h of
    Nothing ->
      return ()
    Just current -> do
      liftIO $ modifyIORef' (labelMapRef h) $ IntMap.insert (toInt current) (joinLabel labels)
  branchBlocks <- emitBranches h (joinLabel labels) labeledBranches
  currentLabelMap <- liftIO $ readIORef $ labelMapRef h
  let (allLabelList, allBranchList) = unzip labeledBranches
  let resolvedLabelList = resolveLabelList currentLabelMap allLabelList
  let incomings =
        flip mapMaybe (zip resolvedLabelList allBranchList) $ \(label, branch) -> do
          values <- LC.getPhiList branch
          return (label, values)
  let joinHead = emitLabel (emitIdentAsLabel (joinLabel labels))
  if null incomings && not (null phiTargets)
    then return $ branchBlocks <> (joinHead : emitOp "unreachable")
    else do
      let (incomingLabels, incomingValues) = unzip incomings
      let phiOps =
            flip concatMap (zip phiTargets (transpose incomingValues)) $ \((phiTarget, phiType), values) -> do
              let phiList = emitPhiList (dataSize h) $ zip values incomingLabels
              let phiOp = unwordsL ["phi", emitLowType phiType, phiList]
              emitOp $ emitValue (dataSize h) (LC.VarLocal phiTarget) <> " = " <> phiOp
      a <- emitLowComp (h {currentLabel = Just (joinLabel labels)}) cont
      return $ branchBlocks <> (joinHead : phiOps <> a)

emitBranches :: Handle -> Label -> [(Label, LC.Comp)] -> IO [Builder]
emitBranches h branchGoal labeledBranches = do
  blocks <-
    forM labeledBranches $ \(label, branch) -> do
      a <- emitLowComp (h {currentLabel = Just label, goalLabel = Just branchGoal}) branch
      return $ emitLabel (emitIdentAsLabel label) : a
  return $ concat blocks

emitJump :: Label -> [Builder]
emitJump label =
  emitOp $ unwordsL ["br", "label", emitIdentAsLabelVar label]

newSwitchLabels :: Gensym.Handle -> Int -> IO SwitchLabels
newSwitchLabels gensymHandle caseCount = do
  switchID <- Gensym.newIdentFromText gensymHandle "switch"
  caseLabels <- mapM (newSwitchCaseLabel gensymHandle switchID) [0 .. caseCount - 1]
  defaultLabel <- newSwitchSpecialLabel gensymHandle switchID "d"
  joinLabel <- newSwitchSpecialLabel gensymHandle switchID "g"
  return $ SwitchLabels {..}

newSwitchCaseLabel :: Gensym.Handle -> Ident -> Int -> IO Ident
newSwitchCaseLabel gensymHandle switchID caseIndex = do
  Gensym.newIdentFromText gensymHandle $ switchLabelPrefix switchID <> "c" <> T.pack (show caseIndex)

newSwitchSpecialLabel :: Gensym.Handle -> Ident -> T.Text -> IO Ident
newSwitchSpecialLabel gensymHandle switchID suffix = do
  Gensym.newIdentFromText gensymHandle $ switchLabelPrefix switchID <> suffix

switchLabelPrefix :: Ident -> T.Text
switchLabelPrefix switchID =
  "switch-label:s" <> T.pack (show (Ident.toInt switchID))

resolveLabelList :: IntMap.IntMap Ident -> [Ident] -> [Ident]
resolveLabelList labelMapRef xs =
  case xs of
    [] ->
      []
    x : rest ->
      case IntMap.lookup (toInt x) labelMapRef of
        Just y ->
          resolveLabelList labelMapRef $ y : rest
        Nothing ->
          x : resolveLabelList labelMapRef rest

emitLowOp :: EmitOp.Handle -> Builder -> LC.Op -> [Builder]
emitLowOp ax prefix op =
  case op of
    LC.StackLifetimeStart {} ->
      []
    LC.StackLifetimeEnd {} ->
      []
    _ ->
      emitOp $ prefix <> EmitOp.emitLowOp ax op

emitPhiList :: DS.DataSize -> [(LC.Value, Ident)] -> Builder
emitPhiList dataSize valueLabelList =
  case valueLabelList of
    [] ->
      ""
    [(value, label)] ->
      showValueLabel dataSize value label
    (value, label) : rest ->
      showValueLabel dataSize value label <> ", " <> emitPhiList dataSize rest

showValueLabel :: DS.DataSize -> LC.Value -> Ident -> Builder
showValueLabel dataSize value label =
  "[" <> emitValue dataSize value <> ", " <> emitIdentAsLabelVar label <> "]"

emitOp :: Builder -> [Builder]
emitOp s =
  ["  " <> s]

emitLabel :: Builder -> Builder
emitLabel s =
  s <> ":"

showBranchList :: [(Integer, Ident)] -> Builder
showBranchList xs =
  "[" <> unwordsL (map (uncurry showBranch) xs) <> "]"

showBranch :: Integer -> Ident -> Builder
showBranch i label =
  emitLowType LT.slotLowType
    <> " "
    <> integerDec i
    <> ", label "
    <> emitIdentAsLabelVar label
