module Language.Common.PiKind
  ( PiKind (..),
    normal,
    fromStmtKind,
    makeFunctionKind,
  )
where

import Binary.Derive (deriveBinary)
import Language.Common.IsConstLike (IsConstLike)
import Language.Common.IsDestinationPassing (IsDestinationPassing)
import Language.Common.StmtKind qualified as SK

data PiKind
  = Normal IsConstLike
  | DestinationPassing IsConstLike
  | DataIntro IsConstLike
  deriving (Show, Eq, Ord)

normal :: PiKind
normal =
  Normal False

fromStmtKind :: SK.StmtKindTermF name binder t -> IsConstLike -> IsDestinationPassing -> PiKind
fromStmtKind stmtKind isConstLike isDestinationPassing =
  case stmtKind of
    SK.DataIntro {} ->
      DataIntro isConstLike
    _ ->
      makeFunctionKind isConstLike isDestinationPassing

makeFunctionKind :: IsConstLike -> IsDestinationPassing -> PiKind
makeFunctionKind isConstLike isDestinationPassing =
  if isDestinationPassing
    then DestinationPassing isConstLike
    else Normal isConstLike

deriveBinary [''PiKind]
