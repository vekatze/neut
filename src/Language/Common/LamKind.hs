module Language.Common.LamKind
  ( LamKindF (..),
    fromLamKind,
    getCodType,
    getIsDestinationPassing,
  )
where

import Binary.Derive (deriveBinary)
import Data.Text qualified as T
import Language.Common.Binder
import Language.Common.IsDestinationPassing
import Language.Common.LocalDefKind (LocalDefKind)

data LamKindF a
  = Normal (Maybe T.Text) IsDestinationPassing a
  | Fix LocalDefKind IsDestinationPassing (BinderF a)
  deriving (Show, Functor, Foldable, Traversable)

fromLamKind :: LamKindF a -> Maybe (BinderF a)
fromLamKind k =
  case k of
    Fix _ _ x ->
      Just x
    _ ->
      Nothing

getCodType :: LamKindF a -> a
getCodType k =
  case k of
    Normal _ _ codType ->
      codType
    Fix _ _ (_, _, _, codType) ->
      codType

getIsDestinationPassing :: LamKindF a -> IsDestinationPassing
getIsDestinationPassing k =
  case k of
    Normal _ isDestinationPassing _ ->
      isDestinationPassing
    Fix _ isDestinationPassing _ ->
      isDestinationPassing

deriveBinary [''LamKindF]
