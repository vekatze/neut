module Language.Common.NominalTag
  ( NominalTag (..),
    toText,
    isTermTag,
    isExpandedTag,
    getHeadOnlyKind,
    isTemplateTag,
  )
where

import Binary.Derive (deriveBinary)
import Data.Set qualified as S
import Data.Text qualified as T
import Language.Common.HeadOnlyKind qualified as HOK
import Language.Common.VarKind qualified as VK

data NominalTag
  = Define
  | Inline
  | Constant
  | Template
  | DefineMeta
  | Data
  | Resource (S.Set VK.TypeAttr)
  deriving (Eq, Ord, Show)

toText :: NominalTag -> T.Text
toText tag =
  case tag of
    Define ->
      "define"
    Inline ->
      "inline"
    Constant ->
      "constant"
    Template ->
      "template"
    DefineMeta ->
      "define-meta"
    Data ->
      "data"
    Resource attrs ->
      T.unwords $ "resource" : VK.reifyAttrs attrs

isTermTag :: NominalTag -> Bool
isTermTag tag =
  case tag of
    Define ->
      True
    Inline ->
      True
    Constant ->
      True
    Template ->
      True
    DefineMeta ->
      True
    Data ->
      False
    Resource _ ->
      False

isExpandedTag :: NominalTag -> Bool
isExpandedTag tag =
  case tag of
    Inline ->
      True
    Constant ->
      True
    Template ->
      True
    DefineMeta ->
      True
    _ ->
      False

getHeadOnlyKind :: NominalTag -> Maybe HOK.HeadOnlyKind
getHeadOnlyKind tag =
  case tag of
    Inline ->
      Just HOK.Inline
    Template ->
      Just HOK.Template
    _ ->
      Nothing

isTemplateTag :: NominalTag -> Bool
isTemplateTag tag =
  case tag of
    Template ->
      True
    _ ->
      False

deriveBinary [''NominalTag]
