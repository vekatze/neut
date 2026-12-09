module Language.Common.HeadOnlyKind
  ( HeadOnlyKind (..),
    toText,
  )
where

import Data.Text qualified as T

data HeadOnlyKind
  = Inline
  | Template

toText :: HeadOnlyKind -> T.Text
toText kind =
  case kind of
    Inline ->
      "inline"
    Template ->
      "template"
