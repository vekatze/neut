module Language.Common.Literal
  ( Literal (..),
    asInt,
  )
where

import Binary.Derive (deriveBinary)
import Language.Common.Rune qualified as RU

data Literal
  = Int Integer
  | Rune RU.Rune
  deriving (Eq, Ord, Show)

asInt :: Literal -> Integer
asInt literal =
  case literal of
    Int value ->
      value
    Rune rune ->
      RU.asInt rune

deriveBinary [''Literal]
