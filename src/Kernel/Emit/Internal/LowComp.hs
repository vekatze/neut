module Kernel.Emit.Internal.LowComp
  ( Handle,
    new,
    emitLowComp,
  )
where

import Control.Monad
import Data.ByteString.Builder
import Data.IORef
import Data.List (transpose)
import Data.Map.Strict qualified as Map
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
import Language.Common.Ident.Reify qualified as Ident
import Language.Common.LowType qualified as LT
import Language.Common.PrimNumSize.Wrap qualified as Wrap
import Language.Common.SlotSize (slotIntSize)
import Language.LowComp.LowComp qualified as LC

type Label =
  Ident

data Handle = Handle
  { gensymHandle :: Gensym.Handle,
    emitOpHandle :: EmitOp.Handle,
    dataSize :: DS.DataSize,
    retType :: Builder,
    currentLabel :: Maybe Label,
    goal :: Maybe Goal
  }

data Goal
  = Join JoinPoint
  | Dispatch (Map.Map Integer Label) Label JoinPoint

data JoinPoint = JoinPoint
  { joinPointLabel :: Label,
    incomingRef :: IORef [Incoming]
  }

type Incoming =
  (Label, [LC.Value])

data SwitchLabels = SwitchLabels
  { caseLabels :: [Label],
    defaultLabel :: Label,
    joinLabel :: Label
  }

new :: Gensym.Handle -> Global.Handle -> Builder -> AllocatorSpec -> IO Handle
new gensymHandle globalHandle retType allocatorSpec = do
  let currentLabel = Nothing
  let goal = Nothing
  let dataSize = Platform.getDataSize (Global.platformHandle globalHandle)
  let emitOpHandle = EmitOp.new dataSize allocatorSpec
  return $ Handle {..}

emitLowComp :: Handle -> LC.FinalComp -> IO [Builder]
emitLowComp h lowComp =
  case lowComp of
    LC.Return d -> do
      case goal h of
        Nothing ->
          return $ emitOp $ unwordsL ["ret", retType h, emitValue (dataSize h) d]
        Just enclosingGoal ->
          return $ emitJumpWithoutValue h enclosingGoal
    LC.ReturnVoid -> do
      case goal h of
        Nothing ->
          return $ emitOp "ret void"
        Just enclosingGoal ->
          return $ emitJumpWithoutValue h enclosingGoal
    LC.Yield values -> do
      case (goal h, currentLabel h) of
        (Just (Dispatch caseLabelMap fallbackLabel _), _)
          | [LC.Int i] <- values ->
              return $ emitJump $ Map.findWithDefault fallbackLabel (toSlotBits i) caseLabelMap
        (Just enclosingGoal, Just current) -> do
          let joinPoint = getJoinPoint enclosingGoal
          modifyIORef' (incomingRef joinPoint) ((current, values) :)
          return $ emitJump $ joinPointLabel joinPoint
        _ ->
          error $ "compiler bug: the block `" <> show (currentLabel h) <> "` can't pass its values to a goal"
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
      ret <- emitLowComp (h {goal = Nothing}) $ LC.Return (LC.VarLocal tmp)
      return $ op <> ret
    LC.Switch d defaultBranch branchList cont -> do
      labels <- newSwitchLabels (gensymHandle h) (length branchList)
      blocks <- emitSwitchBlocks h labels defaultBranch (map snd branchList) cont
      return $ emitSwitchOp h d labels (map fst branchList) <> blocks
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

emitSwitchOp :: Handle -> LC.Value -> SwitchLabels -> [Integer] -> [Builder]
emitSwitchOp h d labels caseTags =
  emitOp $
    unwordsL
      [ "switch",
        emitLowType LT.slotLowType,
        emitValue (dataSize h) d <> ",",
        "label",
        emitIdentAsLabelVar (defaultLabel labels),
        showBranchList $ zip caseTags (caseLabels labels)
      ]

emitSwitchBlocks :: Handle -> SwitchLabels -> LC.FinalComp -> [LC.FinalComp] -> LC.SwitchCont -> IO [Builder]
emitSwitchBlocks h labels defaultBranch caseBranches switchCont = do
  let labeledBranches = zip (caseLabels labels) caseBranches ++ [(defaultLabel labels, defaultBranch)]
  case switchCont of
    LC.Bind phiTargets cont -> do
      joinPoint <- newJoinPoint labels
      branchBlocks <- emitBranches h (Join joinPoint) labeledBranches
      incomings <- reverse <$> readIORef (incomingRef joinPoint)
      let joinHead = emitLabel (emitIdentAsLabel (joinLabel labels))
      if null incomings && not (null phiTargets)
        then return $ branchBlocks <> (joinHead : emitOp "unreachable")
        else do
          a <- emitLowComp (h {currentLabel = Just (joinLabel labels)}) cont
          return $ branchBlocks <> (joinHead : emitPhiOps h phiTargets incomings <> a)
    LC.Dispatch nextDefault nextCases nextCont -> do
      nextLabels <- newSwitchLabels (gensymHandle h) (length nextCases)
      let (nextTags, nextBranches) = unzip nextCases
      let caseLabelMap = Map.fromList $ zip (map toSlotBits nextTags) (caseLabels nextLabels)
      joinPoint <- newJoinPoint labels
      branchBlocks <- emitBranches h (Dispatch caseLabelMap (defaultLabel nextLabels) joinPoint) labeledBranches
      joinBlock <- emitDispatchJoin h joinPoint nextLabels nextTags
      nextBlocks <- emitSwitchBlocks h nextLabels nextDefault nextBranches nextCont
      return $ branchBlocks <> joinBlock <> nextBlocks
    LC.Forward ->
      case goal h of
        Just enclosingGoal ->
          emitBranches h enclosingGoal labeledBranches
        Nothing ->
          error $ "compiler bug: the switch `" <> show (joinLabel labels) <> "` has no enclosing goal"

emitDispatchJoin :: Handle -> JoinPoint -> SwitchLabels -> [Integer] -> IO [Builder]
emitDispatchJoin h joinPoint nextLabels nextTags = do
  incomings <- reverse <$> readIORef (incomingRef joinPoint)
  if null incomings
    then return []
    else do
      selector <- Gensym.newIdentFromText (gensymHandle h) "phi"
      let joinHead = emitLabel (emitIdentAsLabel (joinPointLabel joinPoint))
      let phiOps = emitPhiOps h [(selector, LT.slotLowType)] incomings
      return $ joinHead : phiOps <> emitSwitchOp h (LC.VarLocal selector) nextLabels nextTags

emitPhiOps :: Handle -> [(Ident, LT.LowType)] -> [Incoming] -> [Builder]
emitPhiOps h phiTargets incomings = do
  let (incomingLabels, incomingValues) = unzip incomings
  flip concatMap (zip phiTargets (transpose incomingValues)) $ \((phiTarget, phiType), values) -> do
    let phiList = emitPhiList (dataSize h) $ zip values incomingLabels
    let phiOp = unwordsL ["phi", emitLowType phiType, phiList]
    emitOp $ emitValue (dataSize h) (LC.VarLocal phiTarget) <> " = " <> phiOp

newJoinPoint :: SwitchLabels -> IO JoinPoint
newJoinPoint labels = do
  incomingRef <- newIORef []
  return $ JoinPoint {joinPointLabel = joinLabel labels, incomingRef}

getJoinPoint :: Goal -> JoinPoint
getJoinPoint enclosingGoal =
  case enclosingGoal of
    Join joinPoint ->
      joinPoint
    Dispatch _ _ joinPoint ->
      joinPoint

emitBranches :: Handle -> Goal -> [(Label, LC.FinalComp)] -> IO [Builder]
emitBranches h branchGoal labeledBranches = do
  blocks <-
    forM labeledBranches $ \(label, branch) -> do
      a <- emitLowComp (h {currentLabel = Just label, goal = Just branchGoal}) branch
      return $ emitLabel (emitIdentAsLabel label) : a
  return $ concat blocks

toSlotBits :: Integer -> Integer
toSlotBits =
  Wrap.unsignedOf slotIntSize

emitJump :: Label -> [Builder]
emitJump label =
  emitOp $ unwordsL ["br", "label", emitIdentAsLabelVar label]

emitJumpWithoutValue :: Handle -> Goal -> [Builder]
emitJumpWithoutValue h enclosingGoal =
  case enclosingGoal of
    Join joinPoint ->
      emitJump $ joinPointLabel joinPoint
    Dispatch {} ->
      error $ "compiler bug: the block `" <> show (currentLabel h) <> "` must pass a value to Dispatch"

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
