module Language.Common.Foreign
  ( ForeignF (..),
    ForeignSignature (..),
    Foreign,
    FunctionSignature,
  )
where

import Binary.Derive (deriveBinary)
import Language.Common.BaseLowType qualified as BLT
import Language.Common.ExternalName qualified as EN
import Language.Common.ForeignCodType
import Logger.Hint

data ForeignSignature a
  = Function [a] (ForeignCodType a)
  | Variable a
  deriving (Eq, Functor, Foldable, Traversable)

data ForeignF a
  = Foreign Hint EN.ExternalName (ForeignSignature a)
  deriving (Functor, Foldable, Traversable)

type Foreign =
  ForeignF BLT.BaseLowType

type FunctionSignature =
  ([BLT.BaseLowType], ForeignCodType BLT.BaseLowType)

deriveBinary [''ForeignSignature, ''ForeignF]
