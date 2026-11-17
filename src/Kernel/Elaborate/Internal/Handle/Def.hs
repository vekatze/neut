module Kernel.Elaborate.Internal.Handle.Def
  ( Handle,
    new,
    insert',
    insertMany,
    insertDeclaredMeta,
    getDeclaredMetaSet,
    makeEntry,
    get',
  )
where

import Data.Foldable (toList)
import Data.HashMap.Strict qualified as Map
import Data.HashSet qualified as S
import Data.IORef
import Data.IntSet qualified as IntSet
import Kernel.Common.HashMapRef (insertEntries)
import Language.Common.Binder
import Language.Common.DefiniteDescription qualified as DD
import Language.Term.Inline.Handle qualified as InlineHandle
import Language.Term.Term qualified as TM
import Prelude hiding (lookup, read)

data Handle = Handle
  { defMapRef :: IORef (Map.HashMap DD.DefiniteDescription InlineHandle.DefInfo),
    declaredMetaSetRef :: IORef (S.HashSet DD.DefiniteDescription)
  }

new :: IO Handle
new = do
  defMapRef <- newIORef Map.empty
  declaredMetaSetRef <- newIORef S.empty
  return $ Handle {..}

insertDeclaredMeta :: Handle -> DD.DefiniteDescription -> IO ()
insertDeclaredMeta h dd =
  modifyIORef' (declaredMetaSetRef h) (S.insert dd)

getDeclaredMetaSet :: Handle -> IO (S.HashSet DD.DefiniteDescription)
getDeclaredMetaSet h =
  readIORef (declaredMetaSetRef h)

insert' ::
  Handle ->
  DD.DefiniteDescription ->
  [BinderF TM.Type] ->
  [BinderF TM.Type] ->
  [(BinderF TM.Type, TM.Term)] ->
  TM.Term ->
  TM.Type ->
  Maybe InlineHandle.DefKind ->
  IntSet.IntSet ->
  IO ()
insert' h name impParams expParams defaultParams e typ mDefKind traceSiteIDs =
  insertMany h $ makeEntry name impParams expParams defaultParams e typ mDefKind traceSiteIDs

makeEntry ::
  DD.DefiniteDescription ->
  [BinderF TM.Type] ->
  [BinderF TM.Type] ->
  [(BinderF TM.Type, TM.Term)] ->
  TM.Term ->
  TM.Type ->
  Maybe InlineHandle.DefKind ->
  IntSet.IntSet ->
  [(DD.DefiniteDescription, InlineHandle.DefInfo)]
makeEntry name impParams expParams defaultParams e typ mDefKind traceSiteIDs = do
  defKind <- toList mDefKind
  return
    ( name,
      InlineHandle.DefInfo
        { InlineHandle.defImpParams = impParams,
          InlineHandle.defExpParams = expParams,
          InlineHandle.defDefaultParams = defaultParams,
          InlineHandle.defBody = e,
          InlineHandle.codType = typ,
          InlineHandle.defKind = defKind,
          InlineHandle.traceSiteIDs = traceSiteIDs
        }
    )

insertMany :: Handle -> [(DD.DefiniteDescription, InlineHandle.DefInfo)] -> IO ()
insertMany h =
  insertEntries (defMapRef h)

get' :: Handle -> IO (Map.HashMap DD.DefiniteDescription InlineHandle.DefInfo)
get' h =
  readIORef (defMapRef h)
