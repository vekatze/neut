module Language.Common.Magic
  ( Magic (..),
    WeakMagic (..),
    getCompileTimeName,
  )
where

import Binary.Derive (deriveBinary)
import Data.Text qualified as T
import Language.Common.LowMagic qualified as LM
import Language.Common.ModuleID qualified as MID

data Magic lt ty a
  = LowMagic (LM.LowMagic lt ty a)
  | Calloc ty a a -- Calloc sizeType num size
  | Malloc ty a -- Malloc sizeType size
  | MallocOpaque ty a -- MallocOpaque sizeType size
  | Realloc ty a a -- Realloc sizeType ptr size
  | Free ty a -- Free unitType ptr
  | InspectType MID.ModuleID ty ty -- typeValueExpr, e (both types)
  | EqType MID.ModuleID ty ty
  | ShowType ty -- typeExpr
  | TextCons a a -- rune, text
  | TextUncons MID.ModuleID a -- text
  | MakeSwitch MID.ModuleID a a a -- key, fallback, clauses
  | FreeVariables MID.ModuleID a -- code
  | CompileError a -- msg
  | GetOriginFileName
  | GetOriginLine
  | GetOriginColumn
  deriving (Show, Eq, Functor, Foldable, Traversable)

getCompileTimeName :: Magic lt ty a -> Maybe T.Text
getCompileTimeName magic =
  case magic of
    InspectType {} ->
      Just "inspect-type"
    EqType {} ->
      Just "eq-type"
    ShowType {} ->
      Just "show-type"
    TextCons {} ->
      Just "text-cons"
    TextUncons {} ->
      Just "text-uncons"
    MakeSwitch {} ->
      Just "make-switch"
    FreeVariables {} ->
      Just "free-variables"
    CompileError {} ->
      Just "compile-error"
    GetOriginFileName ->
      Just "get-origin-file-name"
    GetOriginLine ->
      Just "get-origin-line"
    GetOriginColumn ->
      Just "get-origin-column"
    LowMagic {} ->
      Nothing
    Calloc {} ->
      Nothing
    Malloc {} ->
      Nothing
    MallocOpaque {} ->
      Nothing
    Realloc {} ->
      Nothing
    Free {} ->
      Nothing

newtype WeakMagic lt ty a = WeakMagic (Magic lt ty a)
  deriving (Functor, Foldable, Traversable)

deriveBinary [''Magic]
