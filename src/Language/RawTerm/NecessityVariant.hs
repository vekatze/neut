module Language.RawTerm.NecessityVariant
  ( NecessityVariant (..),
    toText,
    layerOffset,
    fromText,
  )
where

import Data.Text qualified as T

data NecessityVariant
  = VariantK
  | VariantT

toText :: NecessityVariant -> T.Text
toText nv =
  case nv of
    VariantK ->
      "letbox"
    VariantT ->
      "letbox-T"

fromText :: T.Text -> Maybe NecessityVariant
fromText t =
  case t of
    "letbox" ->
      return VariantK
    "letbox-T" ->
      return VariantT
    _ ->
      Nothing

layerOffset :: NecessityVariant -> Int
layerOffset nv =
  case nv of
    VariantK ->
      1
    VariantT ->
      0
