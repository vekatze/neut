module Language.WeakTerm.Holes (holesType) where

import Control.Comonad.Cofree
import Data.Set qualified as S
import Language.Common.Binder
import Language.Common.HoleID
import Language.WeakTerm.WeakTerm qualified as WT

holesType :: WT.WeakType -> S.Set HoleID
holesType ty =
  case ty of
    _ :< WT.Tau ->
      S.empty
    _ :< WT.TyVar {} ->
      S.empty
    _ :< WT.TyVarGlobal {} ->
      S.empty
    _ :< WT.TyApp t args ->
      S.unions $ holesType t : map holesType args
    _ :< WT.Pi _ _ impParams expParams defaultParams t ->
      holesBindersType (impParams ++ expParams ++ defaultParams) (holesType t)
    _ :< WT.Data _ _ es ->
      S.unions $ map holesType es
    _ :< WT.Box t ->
      holesType t
    _ :< WT.BoxNoema t ->
      holesType t
    _ :< WT.Embed t ->
      holesType t
    _ :< WT.Code _ t ->
      holesType t
    _ :< WT.PrimType {} ->
      S.empty
    _ :< WT.Void ->
      S.empty
    _ :< WT.Resource _ _ -> do
      S.empty
    _ :< WT.TypeHole h es ->
      S.insert h $ S.unions $ map holesType es

holesBindersType :: [BinderF WT.WeakType] -> S.Set HoleID -> S.Set HoleID
holesBindersType binder zs =
  case binder of
    [] ->
      zs
    ((_, _, _, t) : xts) -> do
      let set1 = holesType t
      let set2 = holesBindersType xts zs
      S.union set1 set2
