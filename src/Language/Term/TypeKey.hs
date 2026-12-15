module Language.Term.TypeKey
  ( TypeKey,
    makeTypeKeys,
    makeClosedTypeKey,
  )
where

import Control.Comonad.Cofree
import Control.Monad.State.Strict
import Data.IntMap qualified as IntMap
import Data.Set qualified as S
import Data.Text qualified as T
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.Ident
import Language.Common.Ident.Reify qualified as Ident
import Language.Common.PiKind qualified as PK
import Language.Common.PrimType qualified as PT
import Language.Common.VarKind qualified as VK
import Language.Term.Term qualified as TM

data TypeKey
  = TauKey
  | BoundVarKey Int
  | FreeVarKey Int
  | GlobalKey DD.DefiniteDescription
  | AppKey TypeKey [TypeKey]
  | PiKey PK.PiKind (S.Set VK.TypeAttr) [(VK.VarKind, TypeKey)] [(VK.VarKind, TypeKey)] [(VK.VarKind, T.Text, TypeKey)] TypeKey
  | DataKey DD.DefiniteDescription [TypeKey]
  | BoxKey TypeKey
  | BoxNoemaKey TypeKey
  | EmbedKey TypeKey
  | CodeKey (S.Set VK.TypeAttr) TypeKey
  | PrimTypeKey PT.PrimType
  | VoidKey
  | ResourceKey DD.DefiniteDescription Int
  deriving (Eq, Ord)

type BinderLevels =
  IntMap.IntMap Int

data FreeVars = FreeVars
  { positions :: IntMap.IntMap Int,
    reversedVars :: [Ident]
  }

noFreeVars :: FreeVars
noFreeVars =
  FreeVars IntMap.empty []

makeTypeKeys :: [TM.Type] -> ([TypeKey], [Ident])
makeTypeKeys ts = do
  let (keys, freeVars) = runState (mapM (makeTypeKey IntMap.empty) ts) noFreeVars
  (keys, reverse $ reversedVars freeVars)

makeClosedTypeKey :: TM.Type -> TypeKey
makeClosedTypeKey t =
  evalState (makeTypeKey IntMap.empty t) noFreeVars

makeTypeKey :: BinderLevels -> TM.Type -> State FreeVars TypeKey
makeTypeKey levels (_ :< t) =
  case t of
    TM.Tau ->
      return TauKey
    TM.TyVar x ->
      case IntMap.lookup (Ident.toInt x) levels of
        Just level ->
          return $ BoundVarKey level
        Nothing ->
          makeFreeVarKey x
    TM.TyVarGlobal _ dd ->
      return $ GlobalKey dd
    TM.TyApp t1 args ->
      AppKey <$> makeTypeKey levels t1 <*> mapM (makeTypeKey levels) args
    TM.Pi piKind piAttrs impParams expParams defaultParams cod -> do
      (impKeys, levels') <- makeBinderKeys levels impParams
      expKeys <- mapM (makeParamKey levels') expParams
      defaultKeys <- mapM (makeParamKey levels') defaultParams
      let defaultKeys' = zipWith (\(k, key) (_, _, x, _) -> (k, Ident.toText x, key)) defaultKeys defaultParams
      PiKey piKind piAttrs impKeys expKeys defaultKeys' <$> makeTypeKey levels' cod
    TM.Data _ dd args ->
      DataKey dd <$> mapM (makeTypeKey levels) args
    TM.Box t1 ->
      BoxKey <$> makeTypeKey levels t1
    TM.BoxNoema t1 ->
      BoxNoemaKey <$> makeTypeKey levels t1
    TM.Embed t1 ->
      EmbedKey <$> makeTypeKey levels t1
    TM.Code attrs t1 ->
      CodeKey attrs <$> makeTypeKey levels t1
    TM.PrimType pt ->
      return $ PrimTypeKey pt
    TM.Void ->
      return VoidKey
    TM.Resource dd resourceID ->
      return $ ResourceKey dd resourceID

makeFreeVarKey :: Ident -> State FreeVars TypeKey
makeFreeVarKey x = do
  freeVars <- get
  case IntMap.lookup (Ident.toInt x) (positions freeVars) of
    Just position ->
      return $ FreeVarKey position
    Nothing -> do
      let position = IntMap.size (positions freeVars)
      put
        FreeVars
          { positions = IntMap.insert (Ident.toInt x) position (positions freeVars),
            reversedVars = x : reversedVars freeVars
          }
      return $ FreeVarKey position

makeBinderKeys ::
  BinderLevels ->
  [(a, VK.VarKind, Ident, TM.Type)] ->
  State FreeVars ([(VK.VarKind, TypeKey)], BinderLevels)
makeBinderKeys levels binders =
  case binders of
    [] ->
      return ([], levels)
    (_, k, x, t) : rest -> do
      key <- makeTypeKey levels t
      let levels' = IntMap.insert (Ident.toInt x) (IntMap.size levels) levels
      (restKeys, levelsFinal) <- makeBinderKeys levels' rest
      return ((k, key) : restKeys, levelsFinal)

makeParamKey :: BinderLevels -> (a, VK.VarKind, Ident, TM.Type) -> State FreeVars (VK.VarKind, TypeKey)
makeParamKey levels (_, k, _, t) =
  (k,) <$> makeTypeKey levels t
