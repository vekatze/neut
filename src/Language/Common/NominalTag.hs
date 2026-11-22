module Language.Common.NominalTag
  ( NominalTag (..),
    nominalTagToText,
    isTermTag,
    isExpandedTag,
    getHeadOnlyKind,
    isTemplateTag,
  )
where

import Binary.Derive (deriveBinary)
import Data.Text qualified as T
import Language.Common.HeadOnlyKind qualified as HOK

data NominalTag
  = Define
  | Inline
  | Constant
  | Template
  | MacroInline
  | Data
  | Resource
  | ResourceActual
  deriving (Eq, Ord, Show)

nominalTagToText :: NominalTag -> T.Text
nominalTagToText tag =
  case tag of
    Define ->
      "define"
    Inline ->
      "inline"
    Constant ->
      "constant"
    Template ->
      "template"
    MacroInline ->
      "inline-meta"
    Data ->
      "data"
    Resource ->
      "resource"
    ResourceActual ->
      "resource-actual"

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
    MacroInline ->
      True
    Data ->
      False
    Resource ->
      False
    ResourceActual ->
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
    MacroInline ->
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
