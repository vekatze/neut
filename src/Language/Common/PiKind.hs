module Language.Common.PiKind
  ( PiKind (..),
    normal,
    fromStmtKind,
    makeFunctionKind,
  )
where

import Binary.Derive (deriveBinary)
import Language.Common.IsConstLike (IsConstLike)
import Language.Common.IsDestPassing (IsDestPassing)
import Language.Common.StmtKind qualified as SK

data PiKind
  = Normal IsConstLike
  | DestPass IsConstLike
  | DataIntro IsConstLike
  deriving (Show, Eq, Ord)

normal :: PiKind
normal =
  Normal False

fromStmtKind :: SK.BaseStmtKindTerm name binder t -> IsConstLike -> IsDestPassing -> PiKind
fromStmtKind stmtKind isConstLike isDestPassing =
  case stmtKind of
    SK.DataIntro {} ->
      DataIntro isConstLike
    _ ->
      makeFunctionKind isConstLike isDestPassing

makeFunctionKind :: IsConstLike -> IsDestPassing -> PiKind
makeFunctionKind isConstLike isDestPassing =
  if isDestPassing
    then DestPass isConstLike
    else Normal isConstLike

deriveBinary [''PiKind]
