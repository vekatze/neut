module Language.Term.TypeKey
  ( TypeKey,
    makeTypeKeys,
  )
where

import Control.Comonad.Cofree
import Data.IntMap qualified as IntMap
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
  | PiKey PK.PiKind [(VK.VarKind, TypeKey)] [(VK.VarKind, TypeKey)] [(VK.VarKind, T.Text, TypeKey)] TypeKey
  | DataKey DD.DefiniteDescription [TypeKey]
  | BoxKey TypeKey
  | BoxNoemaKey TypeKey
  | EmbedKey TypeKey
  | CodeKey TypeKey
  | PrimTypeKey PT.PrimType
  | VoidKey
  | ResourceKey DD.DefiniteDescription Int
  deriving (Eq, Ord)

type BinderLevels =
  IntMap.IntMap Int

makeTypeKeys :: [TM.Type] -> [TypeKey]
makeTypeKeys =
  map (makeTypeKey IntMap.empty)

makeTypeKey :: BinderLevels -> TM.Type -> TypeKey
makeTypeKey levels (_ :< t) =
  case t of
    TM.Tau ->
      TauKey
    TM.TVar x ->
      case IntMap.lookup (Ident.toInt x) levels of
        Just level ->
          BoundVarKey level
        Nothing ->
          FreeVarKey (Ident.toInt x)
    TM.TVarGlobal _ dd ->
      GlobalKey dd
    TM.TyApp t1 args ->
      AppKey (makeTypeKey levels t1) (map (makeTypeKey levels) args)
    TM.Pi piKind impParams expParams defaultParams cod -> do
      let (impKeys, levels') = makeBinderKeys levels impParams
      let (expKeys, levels'') = makeBinderKeys levels' expParams
      let (defaultKeys, levels''') = makeBinderKeys levels'' defaultParams
      let defaultKeys' = zipWith (\(k, key) (_, _, x, _) -> (k, Ident.toText x, key)) defaultKeys defaultParams
      PiKey piKind impKeys expKeys defaultKeys' (makeTypeKey levels''' cod)
    TM.Data _ dd args ->
      DataKey dd (map (makeTypeKey levels) args)
    TM.Box t1 ->
      BoxKey (makeTypeKey levels t1)
    TM.BoxNoema t1 ->
      BoxNoemaKey (makeTypeKey levels t1)
    TM.Embed t1 ->
      EmbedKey (makeTypeKey levels t1)
    TM.Code t1 ->
      CodeKey (makeTypeKey levels t1)
    TM.PrimType pt ->
      PrimTypeKey pt
    TM.Void ->
      VoidKey
    TM.Resource dd resourceID ->
      ResourceKey dd resourceID

makeBinderKeys :: BinderLevels -> [(a, VK.VarKind, Ident, TM.Type)] -> ([(VK.VarKind, TypeKey)], BinderLevels)
makeBinderKeys levels binders =
  case binders of
    [] ->
      ([], levels)
    (_, k, x, t) : rest -> do
      let key = makeTypeKey levels t
      let levels' = IntMap.insert (Ident.toInt x) (IntMap.size levels) levels
      let (restKeys, levelsFinal) = makeBinderKeys levels' rest
      ((k, key) : restKeys, levelsFinal)
