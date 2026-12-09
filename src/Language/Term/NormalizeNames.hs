module Language.Term.NormalizeNames (normalizeNames) where

import Control.Comonad.Cofree
import Control.Monad.State.Strict
import Data.IntMap qualified as IntMap
import Data.Text qualified as T
import Language.Common.Binder (BinderF)
import Language.Common.Const (anonymousVarPrefix)
import Language.Common.Ident
import Language.Common.Ident.Reify qualified as Ident
import Language.Term.Term qualified as TM

type BoundNames =
  IntMap.IntMap Ident

data Names = Names
  { freeNames :: IntMap.IntMap Ident,
    nameCount :: Int
  }

normalizeNames :: TM.Type -> TM.Type
normalizeNames t =
  evalState (normalizeType IntMap.empty t) (Names {freeNames = IntMap.empty, nameCount = 0})

normalizeType :: BoundNames -> TM.Type -> State Names TM.Type
normalizeType bound (m :< t) = do
  t' <- case t of
    TM.Tau ->
      return TM.Tau
    TM.TyVar x ->
      TM.TyVar <$> lookupName bound x
    TM.TyVarGlobal attr dd ->
      return $ TM.TyVarGlobal attr dd
    TM.TyApp t1 args ->
      TM.TyApp <$> normalizeType bound t1 <*> mapM (normalizeType bound) args
    TM.Pi piKind piAttrs impParams expParams defaultParams cod -> do
      (impParams', bound') <- normalizeBinders bound impParams
      expParams' <- mapM (normalizeParam hideName bound') expParams
      defaultParams' <- mapM (normalizeParam id bound') defaultParams
      TM.Pi piKind piAttrs impParams' expParams' defaultParams' <$> normalizeType bound' cod
    TM.Data attr dd args ->
      TM.Data attr dd <$> mapM (normalizeType bound) args
    TM.Box t1 ->
      TM.Box <$> normalizeType bound t1
    TM.BoxNoema t1 ->
      TM.BoxNoema <$> normalizeType bound t1
    TM.Embed t1 ->
      TM.Embed <$> normalizeType bound t1
    TM.Code attrs t1 ->
      TM.Code attrs <$> normalizeType bound t1
    TM.PrimType primType ->
      return $ TM.PrimType primType
    TM.Void ->
      return TM.Void
    TM.Resource dd resourceID ->
      return $ TM.Resource dd resourceID
  return $ m :< t'

normalizeBinders ::
  BoundNames ->
  [BinderF TM.Type] ->
  State Names ([BinderF TM.Type], BoundNames)
normalizeBinders bound binders =
  case binders of
    [] ->
      return ([], bound)
    (m, k, x, t) : rest -> do
      t' <- normalizeType bound t
      x' <- makePositionalName x
      (rest', boundFinal) <- normalizeBinders (IntMap.insert (Ident.toInt x) x' bound) rest
      return ((m, k, x', t') : rest', boundFinal)

normalizeParam :: (Ident -> Ident) -> BoundNames -> BinderF TM.Type -> State Names (BinderF TM.Type)
normalizeParam renameParam bound (m, k, x, t) = do
  t' <- normalizeType bound t
  return (m, k, renameParam x, t')

lookupName :: BoundNames -> Ident -> State Names Ident
lookupName bound x = do
  knownFreeNames <- gets freeNames
  case IntMap.lookup (Ident.toInt x) (IntMap.union bound knownFreeNames) of
    Just x' ->
      return x'
    Nothing -> do
      x' <- makePositionalName x
      modify' $ \names -> names {freeNames = IntMap.insert (Ident.toInt x) x' (freeNames names)}
      return x'

makePositionalName :: Ident -> State Names Ident
makePositionalName x = do
  position <- gets nameCount
  modify' $ \names -> names {nameCount = position + 1}
  return $ I ("_" <> T.pack (show position), Ident.toInt x)

hideName :: Ident -> Ident
hideName x =
  I (anonymousVarPrefix, Ident.toInt x)
