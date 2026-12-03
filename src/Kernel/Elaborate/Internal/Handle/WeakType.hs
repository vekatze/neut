module Kernel.Elaborate.Internal.Handle.WeakType
  ( Handle,
    new,
    WeakTypeEnv,
    insert,
    lookupOrCritical,
    lookupBinderHint,
    get,
  )
where

import App.App (App)
import App.Run (raiseCritical)
import Control.Monad.IO.Class
import Data.IORef
import Data.IntMap qualified as IntMap
import Language.Common.Ident
import Language.Common.Ident.Reify qualified as Ident
import Language.WeakTerm.WeakTerm qualified as WT
import Logger.Hint
import Prelude hiding (lookup)

type WeakTypeEnv =
  IntMap.IntMap WT.WeakType

newtype Handle = Handle
  { weakTypeEnvRef :: IORef (IntMap.IntMap (Hint, WT.WeakType))
  }

new :: IO Handle
new = do
  weakTypeEnvRef <- newIORef IntMap.empty
  return $ Handle {..}

insert :: Handle -> Hint -> Ident -> WT.WeakType -> IO ()
insert h m k v =
  modifyIORef' (weakTypeEnvRef h) $ IntMap.insert (Ident.toInt k) (m, v)

lookupOrCritical :: Handle -> Hint -> Ident -> App WT.WeakType
lookupOrCritical h m k = do
  weakTypeEnv <- liftIO $ readIORef (weakTypeEnvRef h)
  case IntMap.lookup (Ident.toInt k) weakTypeEnv of
    Just (_, t) ->
      return t
    Nothing ->
      raiseCritical m $
        "`" <> Ident.toText' k <> "` is not found in the weak type environment."

lookupBinderHint :: Handle -> Ident -> IO (Maybe Hint)
lookupBinderHint h k = do
  weakTypeEnv <- readIORef (weakTypeEnvRef h)
  return $ fst <$> IntMap.lookup (Ident.toInt k) weakTypeEnv

get :: Handle -> IO WeakTypeEnv
get h =
  IntMap.map snd <$> readIORef (weakTypeEnvRef h)
