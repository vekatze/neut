module Language.WeakTerm.Subst
  ( Handle,
    new,
    TypeEntry (..),
    TypeSubst,
    makeTypeSubst,
    substType,
    substTermBinders,
  )
where

import Control.Comonad.Cofree
import Data.IntMap qualified as IntMap
import Gensym.Handle qualified as Gensym
import Language.Common.Binder
import Language.Common.CreateSymbol qualified as Gensym
import Language.Common.Ident
import Language.Common.Ident.Reify qualified as Ident
import Language.WeakTerm.WeakTerm qualified as WT

data TypeEntry
  = TypeRenaming Ident
  | TypeValue WT.WeakType

type TypeSubst =
  IntMap.IntMap TypeEntry

makeTypeSubst :: [Ident] -> [WT.WeakType] -> TypeSubst
makeTypeSubst xs ts =
  IntMap.fromList $ zip (map Ident.toInt xs) (map TypeValue ts)

newtype Handle = Handle
  { gensymHandle :: Gensym.Handle
  }

new :: Gensym.Handle -> Handle
new gensymHandle = do
  Handle {..}

substType :: Handle -> TypeSubst -> WT.WeakType -> IO WT.WeakType
substType h sub ty =
  case ty of
    m :< WT.TyVar x ->
      case IntMap.lookup (Ident.toInt x) sub of
        Just (TypeRenaming x') ->
          return $ m :< WT.TyVar x'
        Just (TypeValue t) ->
          return t
        Nothing ->
          return ty
    m :< WT.Pi piKind piAttrs impParams expParams defaultParams t -> do
      (impParams', sub') <- substTypeBinders h sub impParams
      expParams' <- substTermBinders h sub' expParams
      defaultParams' <- substTermBinders h sub' defaultParams
      t' <- substType h sub' t
      return $ m :< WT.Pi piKind piAttrs impParams' expParams' defaultParams' t'
    m :< WT.TypeHole holeID es -> do
      es' <- mapM (substType h sub) es
      return $ m :< WT.TypeHole holeID es'
    m :< node ->
      (m :<) <$> WT.traverseTypeIO (substType h sub) node

substTypeBinders ::
  Handle ->
  TypeSubst ->
  [BinderF WT.WeakType] ->
  IO ([BinderF WT.WeakType], TypeSubst)
substTypeBinders h sub binders =
  case binders of
    [] -> do
      return ([], sub)
    (m, k, x, t) : rest -> do
      t' <- substType h sub t
      x' <- Gensym.newIdentFromIdent (gensymHandle h) x
      let sub' = IntMap.insert (Ident.toInt x) (TypeRenaming x') sub
      (rest', sub'') <- substTypeBinders h sub' rest
      return ((m, k, x', t') : rest', sub'')

substTermBinders ::
  Handle ->
  TypeSubst ->
  [BinderF WT.WeakType] ->
  IO [BinderF WT.WeakType]
substTermBinders h sub =
  mapM $ \(m, k, x, t) -> do
    t' <- substType h sub t
    x' <- Gensym.newIdentFromIdent (gensymHandle h) x
    return (m, k, x', t')
