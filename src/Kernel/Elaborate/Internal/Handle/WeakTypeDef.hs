module Kernel.Elaborate.Internal.Handle.WeakTypeDef
  ( Handle,
    TypeDef (..),
    new,
    insertMany,
    lookup',
    read',
  )
where

import Data.HashMap.Strict qualified as Map
import Data.IORef
import Kernel.Common.HashMapRef (insertEntries)
import Language.Common.Binder
import Language.Common.DefiniteDescription qualified as DD
import Language.WeakTerm.WeakTerm qualified as WT
import Prelude hiding (lookup, read)

data TypeDef = TypeDef
  { typeDefParams :: [BinderF WT.WeakType],
    typeDefBody :: WT.WeakType
  }

newtype Handle = Handle
  { typeDefMapRef :: IORef (Map.HashMap DD.DefiniteDescription TypeDef)
  }

new :: IO Handle
new = do
  typeDefMapRef <- newIORef Map.empty
  return $ Handle {..}

insertMany :: Handle -> [(DD.DefiniteDescription, TypeDef)] -> IO ()
insertMany h =
  insertEntries (typeDefMapRef h)

lookup' :: Handle -> DD.DefiniteDescription -> IO (Maybe TypeDef)
lookup' h name = do
  typeDefMap <- readIORef (typeDefMapRef h)
  return $ Map.lookup name typeDefMap

read' :: Handle -> IO (Map.HashMap DD.DefiniteDescription TypeDef)
read' h =
  readIORef (typeDefMapRef h)
