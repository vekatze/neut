module Language.Common.Attr.Lam
  ( AttrF (..),
    Attr,
    normal,
  )
where

import Binary.Derive (deriveBinary)
import Data.Set qualified as S
import Data.Text qualified as T
import Language.Common.IsDestinationPassing
import Language.Common.VarKind qualified as VK

type ID = Int

data AttrF s a = Attr
  { name :: Maybe T.Text,
    isDestinationPassing :: IsDestinationPassing,
    codType :: a,
    typeAttrs :: s,
    identity :: ID
  }
  deriving (Show, Functor, Foldable, Traversable)

type Attr =
  AttrF (S.Set VK.TypeAttr)

normal :: ID -> a -> Attr a
normal i codType =
  Attr {name = Nothing, isDestinationPassing = False, codType, typeAttrs = S.empty, identity = i}

deriveBinary [''AttrF]
