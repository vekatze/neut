module Language.Common.LocalDefKind
  ( LocalDefKind (..),
    toOpacity,
    isMeta,
    getHeadOnlyKind,
    keyword,
    fromText,
  )
where

import Binary.Derive (deriveBinary)
import Data.Text qualified as T
import Language.Common.HeadOnlyKind qualified as HOK
import Language.Common.Opacity qualified as O

data LocalDefKind
  = Define
  | Inline
  | Template
  | InlineMeta
  deriving (Show, Eq)

toOpacity :: LocalDefKind -> O.Opacity
toOpacity k =
  case k of
    Define ->
      O.Opaque
    Inline ->
      O.Clear
    Template ->
      O.Opaque
    InlineMeta ->
      O.Clear

isMeta :: LocalDefKind -> Bool
isMeta k =
  case k of
    Define ->
      False
    Inline ->
      False
    Template ->
      False
    InlineMeta ->
      True

getHeadOnlyKind :: LocalDefKind -> Maybe HOK.HeadOnlyKind
getHeadOnlyKind k =
  case k of
    Define ->
      Nothing
    Inline ->
      Just HOK.Inline
    Template ->
      Just HOK.Template
    InlineMeta ->
      Nothing

fromText :: T.Text -> Maybe LocalDefKind
fromText text =
  case text of
    "define" ->
      Just Define
    "inline" ->
      Just Inline
    "template" ->
      Just Template
    "inline-meta" ->
      Just InlineMeta
    _ ->
      Nothing

keyword :: LocalDefKind -> T.Text
keyword k =
  case k of
    Define ->
      "define"
    Inline ->
      "inline"
    Template ->
      "template"
    InlineMeta ->
      "inline-meta"

deriveBinary [''LocalDefKind]
