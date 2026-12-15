module Language.Common.AttrSpec
  ( AttrSpec (..),
    empty,
    createHole,
    reifyAttrs,
  )
where

import Data.Set qualified as S
import Data.Text qualified as T
import Gensym.Gensym qualified as Gensym
import Gensym.Handle qualified as Gensym
import Language.Common.HoleID (HoleID (HoleID))
import Language.Common.VarKind qualified as VK

data AttrSpec
  = Declared (S.Set VK.TypeAttr)
  | Inferred HoleID
  deriving (Show, Eq)

empty :: AttrSpec
empty =
  Declared S.empty

createHole :: Gensym.Handle -> IO AttrSpec
createHole h =
  Inferred . HoleID <$> Gensym.newCount h

reifyAttrs :: AttrSpec -> [T.Text]
reifyAttrs spec =
  case spec of
    Declared attrs ->
      VK.reifyAttrs attrs
    Inferred _ ->
      ["inferred"]
