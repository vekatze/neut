module Language.Common.AttrSpec
  ( AttrSpec (..),
    empty,
    reifyAttrs,
  )
where

import Data.Set qualified as S
import Data.Text qualified as T
import Language.Common.VarKind qualified as VK

newtype AttrSpec
  = Declared (S.Set VK.TypeAttr)
  deriving (Show, Eq)

empty :: AttrSpec
empty =
  Declared S.empty

reifyAttrs :: AttrSpec -> [T.Text]
reifyAttrs spec =
  case spec of
    Declared attrs ->
      VK.reifyAttrs attrs
