module Language.Common.Attr.Lam
  ( AttrF (..),
    Attr,
    normal,
    normal',
    fromAttr,
  )
where

import Binary.Derive (deriveBinary)
import Data.Set qualified as S
import Data.Text qualified as T
import Language.Common.Binder
import Language.Common.LamKind
import Language.Common.VarKind qualified as VK

type ID = Int

data AttrF s a = Attr
  { lamKind :: LamKindF a,
    typeAttrs :: s,
    identity :: ID
  }
  deriving (Show)

type Attr =
  AttrF (S.Set VK.TypeAttr)

normal :: ID -> a -> Attr a
normal i codType =
  Attr {lamKind = Normal Nothing False codType, typeAttrs = S.empty, identity = i}

normal' :: Maybe T.Text -> Bool -> s -> ID -> a -> AttrF s a
normal' name isDestinationPassing typeAttrs i codType =
  Attr {lamKind = Normal name isDestinationPassing codType, typeAttrs, identity = i}

fromAttr :: AttrF s a -> Maybe (BinderF a)
fromAttr (Attr {lamKind}) =
  fromLamKind lamKind

deriveBinary [''AttrF]
