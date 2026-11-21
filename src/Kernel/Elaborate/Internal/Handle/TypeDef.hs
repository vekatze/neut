module Kernel.Elaborate.Internal.Handle.TypeDef
  ( Handle,
    TypeDefInfo (..),
    TypeDefMap,
    new,
    insertMany,
    get',
  )
where

import Data.HashMap.Strict qualified as Map
import Data.IORef
import Kernel.Common.HashMapRef (insertEntries)
import Language.Common.Binder
import Language.Common.DefiniteDescription qualified as DD
import Language.Term.Term qualified as TM
import Prelude hiding (lookup, read)

data TypeDefInfo = TypeDefInfo
  { typeDefParams :: [BinderF TM.Type],
    typeDefBody :: TM.Type
  }

type TypeDefMap = Map.HashMap DD.DefiniteDescription TypeDefInfo

newtype Handle = Handle
  { typeDefMapRef :: IORef TypeDefMap
  }

new :: IO Handle
new = do
  typeDefMapRef <- newIORef Map.empty
  return $ Handle {..}

insertMany :: Handle -> [(DD.DefiniteDescription, TypeDefInfo)] -> IO ()
insertMany h =
  insertEntries (typeDefMapRef h)

get' :: Handle -> IO TypeDefMap
get' h =
  readIORef (typeDefMapRef h)
