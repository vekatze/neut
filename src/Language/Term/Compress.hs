module Language.Term.Compress
  ( compress,
    compressCollect,
    compressDiscardingTrace,
    compressType,
    compressBinder,
    compressStmtKindTerm,
    compressStmtKindType,
  )
where

import Control.Comonad.Cofree
import Control.Monad
import Control.Monad.State.Strict
import Data.Bifunctor (second)
import Data.IntSet qualified as IntSet
import Language.Common.Binder
import Language.Common.DataInfo qualified as DI
import Language.Common.DecisionTree qualified as DT
import Language.Common.StmtKind
import Language.Term.Term qualified as TM
import Language.Term.TraceID (TraceID (..), noTrace)

data TraceMode
  = PreserveTrace
  | DiscardTrace

compress :: TM.Term -> Cofree TM.TermF ()
compress term =
  evalState (compressCollect term) IntSet.empty

compressCollect :: TM.Term -> State IntSet.IntSet (Cofree TM.TermF ())
compressCollect =
  compressWithTrace PreserveTrace

compressDiscardingTrace :: TM.Term -> State IntSet.IntSet (Cofree TM.TermF ())
compressDiscardingTrace =
  compressWithTrace DiscardTrace

compressWithTrace :: TraceMode -> TM.Term -> State IntSet.IntSet (Cofree TM.TermF ())
compressWithTrace traceMode term = do
  case term of
    _ :< TM.Var x -> do
      return $ () :< TM.Var x
    _ :< TM.VarGlobal g arity -> do
      return $ () :< TM.VarGlobal g arity
    _ :< TM.PiIntro attr impParams expParams defaultParams e -> do
      defaultParams' <- mapM (compressDefaultParam traceMode) defaultParams
      e' <- compressWithTrace traceMode e
      return $ () :< TM.PiIntro attr impParams expParams defaultParams' e'
    _ :< TM.PiElim traceID b e impArgs expArgs defaultArgs -> do
      traceID' <- prepareTraceID traceMode traceID
      e' <- compressWithTrace traceMode e
      expArgs' <- mapM (compressWithTrace traceMode) expArgs
      defaultArgs' <- mapM (traverse $ compressWithTrace traceMode) defaultArgs
      return $ () :< TM.PiElim traceID' b e' impArgs expArgs' defaultArgs'
    _ :< TM.DataIntro attr consName dataArgs consImpArgs consArgs -> do
      consArgs' <- mapM (compressWithTrace traceMode) consArgs
      return $ () :< TM.DataIntro attr consName dataArgs consImpArgs consArgs'
    _ :< TM.DataElim traceID isNoetic oets tree -> do
      traceID' <- prepareTraceID traceMode traceID
      let (os, es, ts) = unzip3 oets
      es' <- mapM (compressWithTrace traceMode) es
      tree' <- compressDecisionTree traceMode tree
      return $ () :< TM.DataElim traceID' isNoetic (zip3 os es' ts) tree'
    _ :< TM.BoxIntro traceID letSeq e -> do
      traceID' <- prepareTraceID traceMode traceID
      letSeq' <- mapM (compressLet traceMode) letSeq
      e' <- compressWithTrace traceMode e
      return $ () :< TM.BoxIntro traceID' letSeq' e'
    _ :< TM.BoxIntroLift t e -> do
      e' <- compressWithTrace traceMode e
      return $ () :< TM.BoxIntroLift t e'
    _ :< TM.EmbedIntro e -> do
      e' <- compressWithTrace traceMode e
      return $ () :< TM.EmbedIntro e'
    _ :< TM.BoxElim traceID castSeq mxt e1 uncastSeq e2 -> do
      traceID' <- prepareTraceID traceMode traceID
      castSeq' <- mapM (compressLet traceMode) castSeq
      e1' <- compressWithTrace traceMode e1
      uncastSeq' <- mapM (compressLet traceMode) uncastSeq
      e2' <- compressWithTrace traceMode e2
      return $ () :< TM.BoxElim traceID' castSeq' mxt e1' uncastSeq' e2'
    _ :< TM.CodeIntro codeVariant e -> do
      e' <- compressWithTrace traceMode e
      return $ () :< TM.CodeIntro codeVariant e'
    _ :< TM.CodeElim traceID e -> do
      traceID' <- prepareTraceID traceMode traceID
      e' <- compressWithTrace traceMode e
      return $ () :< TM.CodeElim traceID' e'
    _ :< TM.TauIntro ty -> do
      return $ () :< TM.TauIntro ty
    _ :< TM.TauElim traceID (mx, k, x) e1 e2 -> do
      traceID' <- prepareTraceID traceMode traceID
      e1' <- compressWithTrace traceMode e1
      e2' <- compressWithTrace traceMode e2
      return $ () :< TM.TauElim traceID' (mx, k, x) e1' e2'
    _ :< TM.Let mxt e1 e2 -> do
      e1' <- compressWithTrace traceMode e1
      e2' <- compressWithTrace traceMode e2
      return $ () :< TM.Let mxt e1' e2'
    _ :< TM.LetRec kind attr mxt impParams expParams defaultParams e cont -> do
      defaultParams' <- mapM (compressDefaultParam traceMode) defaultParams
      e' <- compressWithTrace traceMode e
      cont' <- compressWithTrace traceMode cont
      return $ () :< TM.LetRec kind attr mxt impParams expParams defaultParams' e' cont'
    _ :< TM.Invoke tropeNames body -> do
      body' <- compressWithTrace traceMode body
      return $ () :< TM.Invoke tropeNames body'
    _ :< TM.Prim prim -> do
      return $ () :< TM.Prim prim
    _ :< TM.Magic traceID der -> do
      traceID' <- prepareTraceID traceMode traceID
      der' <- mapM (compressWithTrace traceMode) der
      return $ () :< TM.Magic traceID' der'

prepareTraceID :: TraceMode -> TraceID -> State IntSet.IntSet TraceID
prepareTraceID traceMode traceID = do
  case traceMode of
    PreserveTrace -> do
      collectTraceID traceID
      return traceID
    DiscardTrace ->
      return noTrace

collectTraceID :: TraceID -> State IntSet.IntSet ()
collectTraceID (TraceID rawID) = do
  when (rawID /= 0) $ modify' $ IntSet.insert rawID

compressType :: TM.Type -> Cofree TM.TypeF ()
compressType (_ :< ty) =
  () :< fmap compressType ty

compressBinder :: BinderF TM.Type -> BinderF (Cofree TM.TypeF ())
compressBinder (m, k, x, t) =
  (m, k, x, compressType t)

compressDefaultParam :: TraceMode -> (BinderF TM.Type, TM.Term) -> State IntSet.IntSet (BinderF TM.Type, Cofree TM.TermF ())
compressDefaultParam traceMode (binder, e) = do
  e' <- compressWithTrace traceMode e
  return (binder, e')

compressLet :: TraceMode -> (BinderF TM.Type, TM.Term) -> State IntSet.IntSet (BinderF TM.Type, Cofree TM.TermF ())
compressLet = compressDefaultParam

compressDecisionTree :: TraceMode -> DT.DecisionTree TM.Type TM.Term -> State IntSet.IntSet (DT.DecisionTree TM.Type (Cofree TM.TermF ()))
compressDecisionTree traceMode tree = do
  case tree of
    DT.Leaf xs e -> do
      e' <- compressWithTrace traceMode e
      return $ DT.Leaf xs e'
    DT.Unreachable ->
      return DT.Unreachable
    DT.Switch cursor caseList -> do
      caseList' <- compressCaseList traceMode caseList
      return $ DT.Switch cursor caseList'
    DT.Select tag selector cont -> do
      selector' <- compressDecisionTree traceMode selector
      cont' <- compressDecisionTree traceMode cont
      return $ DT.Select tag selector' cont'

compressCaseList :: TraceMode -> DT.CaseList TM.Type TM.Term -> State IntSet.IntSet (DT.CaseList TM.Type (Cofree TM.TermF ()))
compressCaseList traceMode (fallbackClause, clauseList) = do
  fallbackClause' <- compressDecisionTree traceMode fallbackClause
  clauseList' <- mapM (compressCase traceMode) clauseList
  return (fallbackClause', clauseList')

compressCase :: TraceMode -> DT.Case TM.Type TM.Term -> State IntSet.IntSet (DT.Case TM.Type (Cofree TM.TermF ()))
compressCase traceMode decisionCase = do
  case decisionCase of
    DT.LiteralCase mPat i cont -> do
      cont' <- compressDecisionTree traceMode cont
      return $ DT.LiteralCase mPat i cont'
    DT.ConsCase record@(DT.ConsCaseRecord {..}) -> do
      cont' <- compressDecisionTree traceMode cont
      return $ DT.ConsCase record {DT.cont = cont'}

compressStmtKindTerm :: StmtKindTerm TM.Type -> StmtKindTerm (Cofree TM.TypeF ())
compressStmtKindTerm stmtKind =
  case stmtKind of
    Define ->
      Define
    Inline ->
      Inline
    Constant ->
      Constant
    Template ->
      Template
    DefineMeta ->
      DefineMeta
    Main t ->
      Main (compressType t)
    DataIntro keys ->
      DataIntro keys

compressStmtKindType :: StmtKindType TM.Type -> StmtKindType (Cofree TM.TypeF ())
compressStmtKindType stmtKind =
  case stmtKind of
    Alias ->
      Alias
    Data name params consInfoList ->
      Data name (map compressBinder params) (map (second compressConsInfo) consInfoList)

compressConsInfo ::
  DI.ConsInfo (BinderF TM.Type) ->
  DI.ConsInfo (BinderF (Cofree TM.TypeF ()))
compressConsInfo consInfo =
  consInfo
    { DI.consImpParams = map compressBinder (DI.consImpParams consInfo),
      DI.consParams = map compressBinder (DI.consParams consInfo)
    }
