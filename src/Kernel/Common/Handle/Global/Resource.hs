module Kernel.Common.Handle.Global.Resource
  ( Handle,
    ResourceLayout (..),
    ResourceInfo (..),
    new,
    insertMany,
    lookup,
    isActual,
    layoutOf,
  )
where

import Control.Comonad.Cofree
import Data.HashMap.Strict qualified as Map
import Data.IORef
import Kernel.Common.HashMapRef (insertEntries)
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.IsActual (IsActual)
import Language.Common.PrimNumSize.Wrap qualified as Wrap
import Language.Term.PrimValue qualified as PV
import Language.Term.Term qualified as TM
import Prelude hiding (lookup)

data ResourceLayout
  = Direct
  | Flattened Int
  deriving (Show, Eq)

layoutOf :: TM.Term -> Maybe ResourceLayout
layoutOf term =
  case term of
    _ :< TM.Prim (PV.Int _ size value) -> do
      let byteSize = Wrap.signedOf size value
      if byteSize < 0
        then Just Direct
        else Just $ Flattened $ fromInteger byteSize
    _ ->
      Nothing

data ResourceInfo = ResourceInfo
  { layout :: ResourceLayout,
    isActualResource :: IsActual
  }

newtype Handle = Handle
  { resourceMapRef :: IORef (Map.HashMap DD.DefiniteDescription ResourceInfo)
  }

new :: IO Handle
new = do
  resourceMapRef <- newIORef Map.empty
  return $ Handle {..}

insertMany :: Handle -> [(DD.DefiniteDescription, ResourceInfo)] -> IO ()
insertMany h =
  insertEntries (resourceMapRef h)

isActual :: Handle -> DD.DefiniteDescription -> IO Bool
isActual h dd = do
  resourceMap <- readIORef (resourceMapRef h)
  return $ maybe False isActualResource $ Map.lookup dd resourceMap

lookup :: Handle -> DD.DefiniteDescription -> IO (Maybe ResourceLayout)
lookup h dd = do
  resourceMap <- readIORef (resourceMapRef h)
  return $ layout <$> Map.lookup dd resourceMap
