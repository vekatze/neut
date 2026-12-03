module Language.Common.Attr.VarGlobal (Attr (..), new, constLike) where

import Binary.Derive (deriveBinary)
import Language.Common.Arity
import Language.Common.IsConstLike
import Language.Common.IsDestinationPassing

data Attr = Attr
  { arity :: Arity,
    isConstLike :: IsConstLike,
    isDestinationPassing :: IsDestinationPassing
  }
  deriving (Show)

new :: Arity -> Attr
new arity =
  Attr {arity = arity, isConstLike = False, isDestinationPassing = False}

constLike :: Attr
constLike =
  Attr {arity = zero, isConstLike = True, isDestinationPassing = False}

deriveBinary [''Attr]
