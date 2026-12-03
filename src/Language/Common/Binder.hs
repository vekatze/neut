module Language.Common.Binder (BinderF, getBinderIdent, getBinderKind, getBinderType) where

import Language.Common.Ident
import Language.Common.VarKind
import Logger.Hint

type BinderF a =
  (Hint, VarKind, Ident, a)

getBinderIdent :: BinderF a -> Ident
getBinderIdent (_, _, x, _) =
  x

getBinderKind :: BinderF a -> VarKind
getBinderKind (_, k, _, _) =
  k

getBinderType :: BinderF a -> a
getBinderType (_, _, _, t) =
  t
