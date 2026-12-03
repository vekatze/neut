module Kernel.Common.Handle.Global.Artifact
  ( Handle (..),
    new,
    insert,
    lookupOrCritical,
    insertInputModTimes,
    lookupInputModTimesOrCritical,
  )
where

import App.App (App)
import App.Run (raiseCritical')
import Control.Monad.IO.Class
import Data.HashMap.Strict qualified as Map
import Data.IORef
import Data.Int (Int64)
import Data.Text qualified as T
import Kernel.Common.Artifact qualified as A
import Path
import Prelude hiding (lookup)

data Handle = Handle
  { _artifactMapRef :: IORef (Map.HashMap (Path Abs File) A.ArtifactTime),
    _inputModTimeMapRef :: IORef (Map.HashMap (Path Abs File) [Int64])
  }

new :: IO Handle
new = do
  _artifactMapRef <- newIORef Map.empty
  _inputModTimeMapRef <- newIORef Map.empty
  return $ Handle {..}

insertInputModTimes :: Handle -> Path Abs File -> [Int64] -> IO ()
insertInputModTimes h path modTimes =
  atomicModifyIORef' (_inputModTimeMapRef h) (\mp -> (Map.insert path modTimes mp, ()))

lookupInputModTimesOrCritical :: Handle -> Path Abs File -> App [Int64]
lookupInputModTimesOrCritical h path = do
  mp <- liftIO $ readIORef (_inputModTimeMapRef h)
  case Map.lookup path mp of
    Just modTimes ->
      return modTimes
    Nothing ->
      raiseCritical' $ "No input modification time is registered for the source: " <> T.pack (toFilePath path)

insert :: Handle -> Path Abs File -> A.ArtifactTime -> IO ()
insert h path artifactTime =
  atomicModifyIORef' (_artifactMapRef h) (\mp -> (Map.insert path artifactTime mp, ()))

lookupOrCritical :: Handle -> Path Abs File -> App A.ArtifactTime
lookupOrCritical h path = do
  amap <- liftIO $ readIORef (_artifactMapRef h)
  case Map.lookup path amap of
    Just artifactTime ->
      return artifactTime
    Nothing ->
      raiseCritical' $ "No artifact time is registered for the source: " <> T.pack (toFilePath path)
