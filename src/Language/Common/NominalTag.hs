module Language.Common.NominalTag
  ( NominalTag (..),
    nominalTagToText,
    sameNominalKind,
    isTermTag,
    isExpandedTag,
    isDestPassingTag,
    getHeadOnlyKind,
  )
where

import Binary.Derive (deriveBinary)
import Data.Text qualified as T
import Language.Common.HeadOnlyKind qualified as HOK

data NominalTag
  = Define
  | DestPassing
  | DestPassingInline
  | Inline
  | Constant
  | ConstantMeta
  | Macro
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
    DestPassing ->
      "define"
    DestPassingInline ->
      "inline"
    Inline ->
      "inline"
    Constant ->
      "constant"
    ConstantMeta ->
      "constant-meta"
    Macro ->
      "define-meta"
    MacroInline ->
      "inline-meta"
    Data ->
      "data"
    Resource ->
      "resource"
    ResourceActual ->
      "resource-actual"

sameNominalKind :: NominalTag -> NominalTag -> Bool
sameNominalKind tag1 tag2 =
  nominalTagToText tag1 == nominalTagToText tag2

isTermTag :: NominalTag -> Bool
isTermTag tag =
  case tag of
    Define ->
      True
    DestPassing ->
      True
    DestPassingInline ->
      True
    Inline ->
      True
    Constant ->
      True
    ConstantMeta ->
      True
    Macro ->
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
    DestPassingInline ->
      True
    Inline ->
      True
    Constant ->
      True
    ConstantMeta ->
      True
    Macro ->
      True
    MacroInline ->
      True
    _ ->
      False

isDestPassingTag :: NominalTag -> Bool
isDestPassingTag tag =
  case tag of
    DestPassing ->
      True
    DestPassingInline ->
      True
    _ ->
      False

getHeadOnlyKind :: NominalTag -> Maybe HOK.HeadOnlyKind
getHeadOnlyKind tag =
  case tag of
    Inline ->
      Just HOK.Inline
    DestPassingInline ->
      Just HOK.Inline
    _ ->
      Nothing

deriveBinary [''NominalTag]
