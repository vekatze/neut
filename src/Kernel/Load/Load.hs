module Kernel.Load.Load
  ( Handle,
    load,
    new,
  )
where

import App.App (App)
import App.Run (forP)
import Control.Monad
import Data.Text qualified as T
import Kernel.Common.Cache qualified as Cache
import Kernel.Common.CreateGlobalHandle qualified as Global
import Kernel.Common.ManageCache qualified as Cache
import Kernel.Common.Source qualified as Source
import Kernel.Common.Target
import Logger.Debug qualified as Logger
import Logger.Handle qualified as Logger
import Path.Read (readTextFromPath)
import UnliftIO (MonadIO (liftIO))

data Handle = Handle
  { loggerHandle :: Logger.Handle,
    cacheHandle :: Cache.Handle
  }

new :: Global.Handle -> Handle
new globalHandle@(Global.Handle {..}) = do
  let cacheHandle = Cache.new globalHandle
  Handle {..}

load :: Handle -> Bool -> Target -> [Source.Source] -> App [(Source.Source, Either Cache.DefinitionCache T.Text)]
load h isTraceEnabled target dependenceSeq = do
  liftIO $ Logger.report (loggerHandle h) "Loading source files and caches"
  when isTraceEnabled $ do
    liftIO $ Logger.trace (loggerHandle h) "Trace is enabled; caches will be ignored"
  forP dependenceSeq $ \source -> do
    cacheOrContent <- _load isTraceEnabled (cacheHandle h) target source
    return (source, cacheOrContent)

_load :: Bool -> Cache.Handle -> Target -> Source.Source -> App (Either Cache.DefinitionCache T.Text)
_load isTraceEnabled h t source = do
  mCache <-
    if isTraceEnabled
      then return Nothing
      else Cache.loadDefinitionCache h t source
  case mCache of
    Just cache -> do
      return $ Left cache
    Nothing -> do
      fmap Right $ readTextFromPath $ Source.sourceFilePath source
