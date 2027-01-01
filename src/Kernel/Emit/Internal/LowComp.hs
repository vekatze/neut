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
        Just (Join joinPoint) ->
          return $ emitJump $ joinPointLabel joinPoint
    LC.ReturnVoid -> do
      case goal h of
        Nothing ->
          return $ emitOp "ret void"
        Just (Join joinPoint) ->
          return $ emitJump $ joinPointLabel joinPoint
    LC.Yield values -> do
      case (goal h, currentLabel h) of
        (Just (Join joinPoint), Just current) -> do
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
    LC.Forward ->
      case goal h of
        Just enclosingGoal ->
          emitBranches h enclosingGoal labeledBranches
        Nothing ->
          error $ "compiler bug: the switch `" <> show (joinLabel labels) <> "` has no enclosing goal"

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

emitBranches :: Handle -> Goal -> [(Label, LC.FinalComp)] -> IO [Builder]
emitBranches h branchGoal labeledBranches = do
  blocks <-
    forM labeledBranches $ \(label, branch) -> do
      a <- emitLowComp (h {currentLabel = Just label, goal = Just branchGoal}) branch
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
