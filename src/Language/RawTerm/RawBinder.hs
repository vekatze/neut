module Language.RawTerm.RawBinder (RawBinder, getRawBinderName, getRawBinderKind) where

import Language.Common.VarKind
import Language.RawTerm.RawIdent
import Logger.Hint
import SyntaxTree.C

type RawBinder a =
  (Hint, VarKind, RawIdent, C, C, a)

getRawBinderName :: RawBinder a -> RawIdent
getRawBinderName (_, _, x, _, _, _) =
  x

getRawBinderKind :: RawBinder a -> VarKind
getRawBinderKind (_, k, _, _, _, _) =
  k
