module Language.Term.Extend
  ( extend,
    extendType,
    extendBinder,
    extendStmtKindTerm,
    extendStmtKindType,
  )
where

import Control.Comonad.Cofree
import Data.Bifunctor (second)
import Language.Common.Binder
import Language.Common.DataInfo qualified as DI
import Language.Common.StmtKind
import Language.Term.Term qualified as TM
import Language.Term.Trace qualified as TermTrace
import Language.Term.TraceSites (setTraceID, traceIDOf)
import Logger.Hint (Hint, internalHint)

{-# INLINE _m #-}
_m :: Hint
_m =
  internalHint

extend :: TermTrace.Remapping -> Cofree TM.TermF () -> TM.Term
extend remapping (() :< node) = do
  let traceID = TermTrace.remapOrDrop remapping $ traceIDOf node
  _m :< setTraceID traceID (fmap (extend remapping) node)

extendType :: Cofree TM.TypeF () -> TM.Type
extendType (() :< ty) =
  _m :< fmap extendType ty

extendBinder :: BinderF (Cofree TM.TypeF ()) -> BinderF TM.Type
extendBinder (m, k, x, t) =
  (m, k, x, extendType t)

extendStmtKindTerm :: StmtKindTerm (Cofree TM.TypeF ()) -> StmtKindTerm TM.Type
extendStmtKindTerm stmtKind =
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
      Main (extendType t)
    DataIntro name dataParams consImpParams consParams disc ->
      DataIntro name (map extendBinder dataParams) (map extendBinder consImpParams) (map extendBinder consParams) disc

extendStmtKindType :: StmtKindType (Cofree TM.TypeF ()) -> StmtKindType TM.Type
extendStmtKindType stmtKind =
  case stmtKind of
    Alias ->
      Alias
    Data name params consInfoList isNominal ->
      Data name (map extendBinder params) (map (second extendConsInfo) consInfoList) isNominal

extendConsInfo ::
  DI.ConsInfo (BinderF (Cofree TM.TypeF ())) ->
  DI.ConsInfo (BinderF TM.Type)
extendConsInfo consInfo =
  consInfo
    { DI.consImpParams = map extendBinder (DI.consImpParams consInfo),
      DI.consParams = map extendBinder (DI.consParams consInfo)
    }
