module Command.LSP.Internal.GetAllCachesInModule
  ( Handle,
    new,
    getAllLocationCachesInModule,
    getAllCompletionCachesInModule,
  )
where

import App.App (App)
import App.Run (forP)
import Data.Maybe (catMaybes)
import Kernel.Common.Cache
import Kernel.Common.CreateGlobalHandle qualified as Global
import Kernel.Common.Handle.Global.Module (getAllSourcePathInModule)
import Kernel.Common.Handle.Global.Path qualified as Path
import Kernel.Common.ManageCache qualified as Cache
import Kernel.Common.Module
import Kernel.Common.Source
import Kernel.Common.Source.ShiftToLatest qualified as STL
import Kernel.Common.Target (Target (WholeModule))
import Path

data Handle = Handle
  { shiftToLatestHandle :: STL.Handle,
    pathHandle :: Path.Handle
  }

new :: Global.Handle -> Handle
new (Global.Handle {..}) = do
  let shiftToLatestHandle = STL.new antecedentHandle
  Handle {..}

getAllLocationCachesInModule :: Handle -> Module -> App [(Source, LocationCache)]
getAllLocationCachesInModule h someModule = do
  sourcePathList <- getAllSourcePathInModule someModule
  fmap catMaybes $ forP sourcePathList $ \path -> getLocationCache h someModule path

getLatestSource :: Handle -> Module -> Path Abs File -> App Source
getLatestSource h someModule filePath = do
  STL.shiftToLatest (shiftToLatestHandle h) $
    Source
      { sourceFilePath = filePath,
        sourceModule = someModule,
        sourceHint = Nothing,
        sourceImportLocator = Nothing
      }

getLocationCache :: Handle -> Module -> Path Abs File -> App (Maybe (Source, LocationCache))
getLocationCache h someModule filePath = do
  source <- getLatestSource h someModule filePath
  cacheOrNone <- Cache.loadLocationCache (pathHandle h) WholeModule source
  case cacheOrNone of
    Nothing ->
      return Nothing
    Just cache ->
      return $ Just (source, cache)

getAllCompletionCachesInModule :: Handle -> Module -> App [(Source, CompletionCache)]
getAllCompletionCachesInModule h someModule = do
  sourcePathList <- getAllSourcePathInModule someModule
  fmap catMaybes $ forP sourcePathList $ \path -> getCompletionCache h someModule path

getCompletionCache :: Handle -> Module -> Path Abs File -> App (Maybe (Source, CompletionCache))
getCompletionCache h someModule filePath = do
  source <- getLatestSource h someModule filePath
  cachePath <- Path.getSourceCompletionCachePath (pathHandle h) WholeModule source
  cacheOrNone <- Cache.loadCompletionCacheOptimistically cachePath
  case cacheOrNone of
    Nothing ->
      return Nothing
    Just cache ->
      return $ Just (source, cache)
