module Kernel.Elaborate.Internal.Handle.Def
  ( Handle,
    DefInfo (..),
    DefKind (..),
    new,
    insert,
    insertMany,
    insertDeclaredExpanded,
    getDeclaredExpandedSet,
    makeEntry,
    get,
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
import Language.Term.Term qualified as TM

data DefKind
  = Define
  | Inline
  | Template
  | DefineMeta
  | DataIntro
  deriving (Eq, Show)

data DefInfo = DefInfo
  { defImpParams :: [BinderF TM.Type],
    defExpParams :: [BinderF TM.Type],
    defDefaultParams :: [(BinderF TM.Type, TM.Term)],
    defBody :: TM.Term,
    codType :: TM.Type,
    defKind :: DefKind,
    traceSiteIDs :: IntSet.IntSet
  }

data Handle = Handle
  { defMapRef :: IORef (Map.HashMap DD.DefiniteDescription DefInfo),
    declaredExpandedSetRef :: IORef (S.HashSet DD.DefiniteDescription)
  }

new :: IO Handle
new = do
  defMapRef <- newIORef Map.empty
  declaredExpandedSetRef <- newIORef S.empty
  return $ Handle {..}

insertDeclaredExpanded :: Handle -> DD.DefiniteDescription -> IO ()
insertDeclaredExpanded h dd =
  modifyIORef' (declaredExpandedSetRef h) (S.insert dd)

getDeclaredExpandedSet :: Handle -> IO (S.HashSet DD.DefiniteDescription)
getDeclaredExpandedSet h =
  readIORef (declaredExpandedSetRef h)

insert ::
  Handle ->
  DD.DefiniteDescription ->
  [BinderF TM.Type] ->
  [BinderF TM.Type] ->
  [(BinderF TM.Type, TM.Term)] ->
  TM.Term ->
  TM.Type ->
  Maybe DefKind ->
  IntSet.IntSet ->
  IO ()
insert h name impParams expParams defaultParams e typ mDefKind traceSiteIDs =
  insertMany h $ makeEntry name impParams expParams defaultParams e typ mDefKind traceSiteIDs

makeEntry ::
  DD.DefiniteDescription ->
  [BinderF TM.Type] ->
  [BinderF TM.Type] ->
  [(BinderF TM.Type, TM.Term)] ->
  TM.Term ->
  TM.Type ->
  Maybe DefKind ->
  IntSet.IntSet ->
  [(DD.DefiniteDescription, DefInfo)]
makeEntry name impParams expParams defaultParams e typ mDefKind traceSiteIDs = do
  defKind <- toList mDefKind
  return
    ( name,
      DefInfo
        { defImpParams = impParams,
          defExpParams = expParams,
          defDefaultParams = defaultParams,
          defBody = e,
          codType = typ,
          defKind = defKind,
          traceSiteIDs = traceSiteIDs
        }
    )

insertMany :: Handle -> [(DD.DefiniteDescription, DefInfo)] -> IO ()
insertMany h =
  insertEntries (defMapRef h)

get :: Handle -> IO (Map.HashMap DD.DefiniteDescription DefInfo)
get h =
  readIORef (defMapRef h)
