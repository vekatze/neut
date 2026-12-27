module Language.Term.TraceSites
  ( annotate,
    annotateRoot,
    traceIDOf,
    setTraceID,
    traceIDSet,
    Blocker (..),
    findBlocker,
    describeBlocker,
    describeTraceBlocker,
  )
where

import Control.Applicative ((<|>))
import Control.Comonad.Cofree
import Data.Foldable (asum, toList)
import Data.IORef
import Data.IntSet qualified as IntSet
import Data.Text qualified as T
import Language.Common.BaseLowType qualified as BLT
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.ExternalName qualified as EN
import Language.Common.LowMagic qualified as LM
import Language.Common.Magic qualified as M
import Language.Term.Children (termChildren)
import Language.Term.Term qualified as TM
import Language.Term.Trace qualified as TermTrace
import Language.Term.TraceID
import Logger.Hint

annotate :: TermTrace.Handle -> TM.Term -> IO (TM.Term, IntSet.IntSet)
annotate traceHandle term = do
  traceIDsRef <- newIORef IntSet.empty
  term' <- forTermM term $ \m node -> do
    node' <- annotateNode traceHandle m node
    let TraceID rawID = traceIDOf node'
    if rawID == 0
      then return ()
      else modifyIORef' traceIDsRef $ IntSet.insert rawID
    return node'
  traceIDs <- readIORef traceIDsRef
  return (term', traceIDs)

annotateRoot :: TermTrace.Handle -> TM.Term -> IO TM.Term
annotateRoot traceHandle term@(m :< node) = do
  if isTraceRoot node
    then do
      node' <- annotateNode traceHandle m node
      return $ m :< node'
    else return term

annotateNode :: TermTrace.Handle -> Hint -> TM.TermF TM.Term -> IO (TM.TermF TM.Term)
annotateNode traceHandle m node = do
  if traceIDOf node /= noTrace
    then return node
    else do
      if null $ hintFilePath m
        then return node
        else do
          traceID <- TermTrace.registerSourceSite traceHandle m
          return $ setTraceID traceID node

traceIDOf :: TM.TermF a -> TraceID
traceIDOf node = do
  case node of
    TM.PiElim traceID _ _ _ _ _ ->
      traceID
    TM.DataElim traceID _ _ _ ->
      traceID
    TM.BoxIntro traceID _ _ ->
      traceID
    TM.BoxElim traceID _ _ _ _ _ ->
      traceID
    TM.CodeElim traceID _ ->
      traceID
    TM.TauElim traceID _ _ _ ->
      traceID
    TM.Magic traceID _ ->
      traceID
    _ ->
      noTrace

setTraceID :: TraceID -> TM.TermF a -> TM.TermF a
setTraceID traceID node = do
  case node of
    TM.PiElim _ kind callee impArgs expArgs defaultArgs ->
      TM.PiElim traceID kind callee impArgs expArgs defaultArgs
    TM.DataElim _ isNoetic oets tree ->
      TM.DataElim traceID isNoetic oets tree
    TM.BoxIntro _ letSeq body ->
      TM.BoxIntro traceID letSeq body
    TM.BoxElim _ castSeq binder value uncastSeq body ->
      TM.BoxElim traceID castSeq binder value uncastSeq body
    TM.CodeElim _ body ->
      TM.CodeElim traceID body
    TM.TauElim _ binder value body ->
      TM.TauElim traceID binder value body
    TM.Magic _ magic ->
      TM.Magic traceID magic
    _ ->
      node

traceIDSet :: TM.Term -> IntSet.IntSet
traceIDSet =
  collectTraceIDs IntSet.empty

collectTraceIDs :: IntSet.IntSet -> TM.Term -> IntSet.IntSet
collectTraceIDs traceIDs (_ :< node) = do
  let TraceID rawID = traceIDOf node
  let traceIDs' =
        if rawID == 0
          then traceIDs
          else IntSet.insert rawID traceIDs
  foldl' collectTraceIDs traceIDs' $ termChildren node

data Blocker = Blocker
  { blockerHint :: Hint,
    blockerTraceID :: TraceID,
    blockerKind :: BlockerKind
  }

data BlockerKind
  = OpaqueApplication DD.DefiniteDescription [TM.Term]
  | StuckApplication
  | StuckMatch
  | BoxComputation
  | BoxElimination
  | StageElimination
  | TypeElimination
  | MagicOperation T.Text T.Text

findBlocker :: TM.Term -> Maybe Blocker
findBlocker (m :< node) =
  case node of
    TM.Let _ rhs body ->
      findBlocker rhs <|> findBlocker body
    TM.LetRec _ _ _ _ _ _ _ cont ->
      findBlocker cont
    TM.DataIntro _ _ _ _ args ->
      firstBlocker args
    TM.BoxIntroLift _ child ->
      findBlocker child
    TM.EmbedIntro child ->
      findBlocker child
    TM.PiElim traceID _ callee _ args defaults ->
      firstBlocker (callee : args ++ foldMap toList defaults)
        <|> Just (Blocker m traceID (applicationKind callee args))
    TM.DataElim traceID _ oets _ ->
      firstBlocker (map (\(_, e, _) -> e) oets)
        <|> Just (Blocker m traceID StuckMatch)
    TM.CodeElim traceID child ->
      findBlocker child <|> Just (Blocker m traceID StageElimination)
    TM.TauElim traceID _ child _ ->
      findBlocker child <|> Just (Blocker m traceID TypeElimination)
    TM.Magic traceID magic ->
      if isValueMagic magic
        then Nothing
        else
          firstBlocker (toList magic)
            <|> Just
              ( Blocker
                  m
                  traceID
                  (MagicOperation (describeMagicCall magic) (describeMagicBlocker magic))
              )
    TM.BoxIntro traceID _ _ ->
      Just (Blocker m traceID BoxComputation)
    TM.BoxElim traceID _ _ _ _ _ ->
      Just (Blocker m traceID BoxElimination)
    TM.Var {} ->
      Nothing
    TM.VarGlobal {} ->
      Nothing
    TM.PiIntro {} ->
      Nothing
    TM.CodeIntro {} ->
      Nothing
    TM.TauIntro {} ->
      Nothing
    TM.Prim {} ->
      Nothing
    TM.Invoke {} ->
      Nothing

firstBlocker :: [TM.Term] -> Maybe Blocker
firstBlocker =
  asum . map findBlocker

applicationKind :: TM.Term -> [TM.Term] -> BlockerKind
applicationKind callee args =
  case callee of
    _ :< TM.VarGlobal _ dd ->
      OpaqueApplication dd args
    _ ->
      StuckApplication

describeBlocker :: Blocker -> T.Text
describeBlocker blocker =
  case blockerKind blocker of
    OpaqueApplication callee args ->
      "an opaque function application `" <> DD.bodyPathText callee <> renderArgList args <> "`"
    StuckApplication ->
      "an opaque application"
    StuckMatch ->
      "a pattern matching"
    BoxComputation ->
      "a layer introduction"
    BoxElimination ->
      "a layer elimination"
    StageElimination ->
      "a stage elimination"
    TypeElimination ->
      "a type elimination"
    MagicOperation description _ ->
      "`" <> description <> "`"

describeTraceBlocker :: Blocker -> T.Text
describeTraceBlocker blocker =
  case blockerKind blocker of
    OpaqueApplication _ _ ->
      "Found an opaque function application"
    StuckApplication ->
      "Found an application"
    StuckMatch ->
      "Found a pattern matching"
    BoxComputation ->
      "Found a layer introduction"
    BoxElimination ->
      "Found a layer elimination"
    StageElimination ->
      "Found a stage elimination"
    TypeElimination ->
      "Found a type elimination"
    MagicOperation _ description ->
      "Found " <> description

renderArgList :: [TM.Term] -> T.Text
renderArgList args =
  if null args
    then "()"
    else "(..)"

describeMagicCall :: M.Magic BLT.BaseLowType TM.Type TM.Term -> T.Text
describeMagicCall magic =
  case magic of
    M.LowMagic (LM.External _ _ name args _) ->
      "magic external " <> EN.reify name <> renderArgList args
    _ ->
      T.pack (describeMagic magic)

describeMagicBlocker :: M.Magic BLT.BaseLowType TM.Type TM.Term -> T.Text
describeMagicBlocker magic =
  case magic of
    M.LowMagic (LM.External {}) ->
      "a runtime-only external function"
    _ ->
      "a runtime-only operation"

describeMagic :: M.Magic lt ty a -> String
describeMagic magic = do
  case magic of
    M.LowMagic lowMagic ->
      case lowMagic of
        LM.Cast {} ->
          "magic cast"
        LM.Store {} ->
          "magic store"
        LM.Load {} ->
          "magic load"
        LM.Shift {} ->
          "magic shift"
        LM.Alloca {} ->
          "magic alloca"
        LM.External _ _ name _ _ ->
          "magic external " <> T.unpack (EN.reify name)
        LM.Global name _ ->
          "magic external " <> T.unpack (EN.reify name)
        LM.OpaqueValue {} ->
          "magic opaque-value"
        LM.CallType {} ->
          "magic call-type"
    M.Calloc {} ->
      "magic calloc"
    M.Malloc {} ->
      "magic malloc"
    M.MallocOpaque {} ->
      "magic malloc-opaque"
    M.Realloc {} ->
      "magic realloc"
    M.Free {} ->
      "magic free"
    M.InspectType {} ->
      "magic inspect-type"
    M.EqType {} ->
      "magic eq-type"
    M.ShowType {} ->
      "magic show-type"
    M.TextCons {} ->
      "magic text-cons"
    M.TextUncons {} ->
      "magic text-uncons"
    M.MakeSwitch {} ->
      "magic make-switch"
    M.FreeVariables {} ->
      "magic free-variables"
    M.CompileError {} ->
      "magic compile-error"
    M.GetOriginFileName ->
      "magic get-origin-file-name"
    M.GetOriginLine ->
      "magic get-origin-line"
    M.GetOriginColumn ->
      "magic get-origin-column"

isTraceRoot :: TM.TermF a -> Bool
isTraceRoot node = do
  case node of
    TM.PiElim {} ->
      True
    TM.DataElim {} ->
      True
    TM.BoxIntro {} ->
      True
    TM.BoxElim {} ->
      True
    TM.CodeElim {} ->
      True
    TM.TauElim {} ->
      True
    TM.Magic _ magic ->
      not (isValueMagic magic)
    TM.Var {} ->
      False
    TM.VarGlobal {} ->
      False
    TM.PiIntro {} ->
      False
    TM.DataIntro {} ->
      False
    TM.BoxIntroLift {} ->
      False
    TM.EmbedIntro {} ->
      False
    TM.CodeIntro {} ->
      False
    TM.TauIntro {} ->
      False
    TM.Let {} ->
      False
    TM.LetRec {} ->
      False
    TM.Invoke {} ->
      False
    TM.Prim {} ->
      False

isValueMagic :: M.Magic lt ty a -> Bool
isValueMagic magic =
  case magic of
    M.LowMagic (LM.OpaqueValue _) ->
      True
    _ ->
      False

forTermM :: TM.Term -> (Hint -> TM.TermF TM.Term -> IO (TM.TermF TM.Term)) -> IO TM.Term
forTermM (m :< node) transform = do
  node' <- TM.traverseTermIO (\e -> forTermM e transform) node
  node'' <- transform m node'
  return $ m :< node''
