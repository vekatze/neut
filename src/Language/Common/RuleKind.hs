module Language.Common.RuleKind
  ( RuleKind (..),
    toText,
  )
where

import Binary.Derive (deriveBinary)
import Data.Text qualified as T

data RuleKind
  = RuleLeft
  | RuleRight
  deriving (Show, Eq)

toText :: RuleKind -> T.Text
toText kind =
  case kind of
    RuleLeft ->
      "rule-left"
    RuleRight ->
      "rule-right"

deriveBinary [''RuleKind]
