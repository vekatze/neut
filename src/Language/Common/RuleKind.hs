module Language.Common.RuleKind
  ( RuleKind (..),
    ruleKindToKeyword,
  )
where

import Binary.Derive (deriveBinary)
import Data.Text qualified as T

data RuleKind
  = RuleLeft
  | RuleRight
  deriving (Show, Eq)

ruleKindToKeyword :: RuleKind -> T.Text
ruleKindToKeyword kind =
  case kind of
    RuleLeft ->
      "rule-left"
    RuleRight ->
      "rule-right"

deriveBinary [''RuleKind]
