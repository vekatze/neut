module Language.WeakTerm.Eq (eqType) where

import Control.Comonad.Cofree
import Language.Common.Binder (BinderF)
import Language.Common.Ident.Reify qualified as Ident
import Language.WeakTerm.WeakTerm qualified as WT

eqType :: WT.WeakType -> WT.WeakType -> Bool
eqType (_ :< ty1) (_ :< ty2)
  | WT.Tau <- ty1,
    WT.Tau <- ty2 =
      True
  | WT.TyVar x1 <- ty1,
    WT.TyVar x2 <- ty2 =
      x1 == x2
  | WT.TyVarGlobal _ dd1 <- ty1,
    WT.TyVarGlobal _ dd2 <- ty2 =
      dd1 == dd2
  | WT.TyApp t1 args1 <- ty1,
    WT.TyApp t2 args2 <- ty2 = do
      let b1 = eqType t1 t2
      let b2 = length args1 == length args2
      let b3 = all (uncurry eqType) $ zip args1 args2
      b1 && b2 && b3
  | WT.Pi pk1 piAttrs1 impParams1 expParams1 defaultParams1 cod1 <- ty1,
    WT.Pi pk2 piAttrs2 impParams2 expParams2 defaultParams2 cod2 <- ty2 = do
      let b1 = pk1 == pk2 && piAttrs1 == piAttrs2
      let b2 = eqImpParams impParams1 impParams2
      let b3 = eqExpParams expParams1 expParams2
      let b4 = eqDefaultBinderType defaultParams1 defaultParams2
      let b5 = eqType cod1 cod2
      b1 && b2 && b3 && b4 && b5
  | WT.Data attr1 name1 es1 <- ty1,
    WT.Data attr2 name2 es2 <- ty2 = do
      let b1 = name1 == name2
      let b2 = all (uncurry eqType) $ zip es1 es2
      let b3 = attr1 == attr2
      b1 && b2 && b3
  | WT.Box t1 <- ty1,
    WT.Box t2 <- ty2 =
      eqType t1 t2
  | WT.BoxNoema t1 <- ty1,
    WT.BoxNoema t2 <- ty2 =
      eqType t1 t2
  | WT.Embed t1 <- ty1,
    WT.Embed t2 <- ty2 =
      eqType t1 t2
  | WT.Code attrs1 t1 <- ty1,
    WT.Code attrs2 t2 <- ty2 =
      attrs1 == attrs2 && eqType t1 t2
  | WT.PrimType pt1 <- ty1,
    WT.PrimType pt2 <- ty2 =
      pt1 == pt2
  | WT.Void <- ty1,
    WT.Void <- ty2 =
      True
  | WT.Resource _ id1 <- ty1,
    WT.Resource _ id2 <- ty2 =
      id1 == id2
  | WT.TypeHole h1 es1 <- ty1,
    WT.TypeHole h2 es2 <- ty2 = do
      let b1 = h1 == h2
      let b2 = all (uncurry eqType) $ zip es1 es2
      b1 && b2
  | otherwise =
      False

eqExpParams :: [BinderF WT.WeakType] -> [BinderF WT.WeakType] -> Bool
eqExpParams xts1 xts2 =
  length xts1 == length xts2
    && and (zipWith (\(_, k1, _, t1) (_, k2, _, t2) -> k1 == k2 && eqType t1 t2) xts1 xts2)

eqDefaultBinderType :: [BinderF WT.WeakType] -> [BinderF WT.WeakType] -> Bool
eqDefaultBinderType xts1 xts2
  | [] <- xts1,
    [] <- xts2 =
      True
  | (_, k1, x1, t1) : rest1 <- xts1,
    (_, k2, x2, t2) : rest2 <- xts2 = do
      let b1 = k1 == k2 && Ident.toText x1 == Ident.toText x2
      let b2 = eqType t1 t2
      let b3 = eqDefaultBinderType rest1 rest2
      b1 && b2 && b3
  | otherwise =
      False

eqImpParams :: [BinderF WT.WeakType] -> [BinderF WT.WeakType] -> Bool
eqImpParams xts1 xts2
  | [] <- xts1,
    [] <- xts2 =
      True
  | (_, k1, x1, t1) : rest1 <- xts1,
    (_, k2, x2, t2) : rest2 <- xts2 = do
      let b1 = k1 == k2 && x1 == x2
      let b2 = eqType t1 t2
      let b3 = eqImpParams rest1 rest2
      b1 && b2 && b3
  | otherwise =
      False
