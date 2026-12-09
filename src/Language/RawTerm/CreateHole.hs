module Language.RawTerm.CreateHole
  ( createTypeHole,
    quoteInferred,
  )
where

import Control.Comonad.Cofree
import Gensym.Gensym qualified as Gensym
import Gensym.Handle qualified as Gensym
import Language.Common.AttrSpec qualified as AS
import Language.Common.CodeVariant qualified as CV
import Language.Common.HoleID (HoleID (HoleID))
import Language.RawTerm.RawTerm
import Logger.Hint

{-# INLINE createTypeHole #-}
createTypeHole :: Gensym.Handle -> Hint -> IO RawType
createTypeHole h m = do
  i <- HoleID <$> Gensym.newCount h
  return $ m :< TypeHole i

quoteInferred :: Gensym.Handle -> RawTerm -> IO RawTerm
quoteInferred h e@(m :< _) = do
  spec <- AS.createHole h
  return $ m :< CodeIntro CV.CodeVariantK spec [] [] (e, [])
