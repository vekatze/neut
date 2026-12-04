module Kernel.Common.ManageCache
  ( Handle,
    new,
    saveDefinitionCache,
    saveCompletionCache,
    saveLocationCache,
    loadDefinitionCache,
    readRecordedInputModTimes,
    toRecordedModTime,
    loadCompletionCacheOptimistically,
    loadLocationCache,
    isEntryPointCompilationSkippable,
    needsCompilation,
    invalidate,
  )
where

import App.App (App)
import Control.Monad.IO.Class
import Data.Binary
import Data.Binary.Get (ByteOffset, runGetOrFail)
import Data.ByteString.Lazy qualified as L
import Data.Int (Int64)
import Data.Maybe
import Data.Text qualified as T
import Data.Time (UTCTime, getCurrentTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Kernel.Common.Artifact qualified as A
import Kernel.Common.Cache qualified as Cache
import Kernel.Common.CreateGlobalHandle qualified as Global
import Kernel.Common.Handle.Global.Artifact qualified as Artifact
import Kernel.Common.Handle.Global.Path qualified as Path
import Kernel.Common.Handle.Global.Reuse qualified as Reuse
import Kernel.Common.OutputKind qualified as OK
import Kernel.Common.Source qualified as Source
import Kernel.Common.Target
import Language.Term.Trace qualified as TermTrace
import Logger.Debug qualified as Logger
import Logger.Handle qualified as Logger
import Path
import Path.IO
import Path.Write (placeAtomically)
import System.IO (IOMode (ReadMode), withBinaryFile)

data Handle = Handle
  { pathHandle :: Path.Handle,
    artifactHandle :: Artifact.Handle,
    loggerHandle :: Logger.Handle,
    termTraceHandle :: TermTrace.Handle,
    reuseHandle :: Reuse.Handle
  }

new :: Global.Handle -> Handle
new (Global.Handle {..}) =
  Handle {..}

saveDefinitionCache :: Global.Handle -> Path.Handle -> Target -> Source.Source -> UTCTime -> Cache.DefinitionCache -> App ()
saveDefinitionCache globalHandle h t source timeStamp cache = do
  cachePath <- Path.getDefinitionCachePath h t source
  ensureDir $ parent cachePath
  lowCache <- liftIO $ Cache.compress (Global.termTraceHandle globalHandle) cache
  inputModTimes <- Artifact.lookupInputModTimesOrCritical (Global.artifactHandle globalHandle) (Source.sourceFilePath source)
  liftIO $ placeAtomically cachePath timeStamp $ \stagingPath -> do
    encodeFile (toFilePath stagingPath) (inputModTimes, lowCache)

toRecordedModTime :: UTCTime -> Int64
toRecordedModTime time =
  floor $ utcTimeToPOSIXSeconds time * 1000000000

readRecordedInputModTimes :: Path Abs File -> IO (Maybe [Int64])
readRecordedInputModTimes cachePath = do
  withBinaryFile (toFilePath cachePath) ReadMode $ \handle -> do
    content <- L.hGetContents handle
    case runGetOrFail get content of
      Right (_, _, modTimes) ->
        return $ Just modTimes
      Left _ ->
        return Nothing

saveCompletionCache :: Path.Handle -> Target -> Source.Source -> Cache.CompletionCache -> App ()
saveCompletionCache h t source cache = do
  cachePath <- Path.getCompletionCachePath h t source
  ensureDir $ parent cachePath
  timeStamp <- liftIO getCurrentTime
  liftIO $ placeAtomically cachePath timeStamp $ \stagingPath -> do
    encodeFile (toFilePath stagingPath) cache

saveLocationCache :: Path.Handle -> Target -> Source.Source -> UTCTime -> Cache.LocationCache -> App ()
saveLocationCache h t source timeStamp cache = do
  cachePath <- Path.getLocationCachePath h t source
  ensureDir $ parent cachePath
  liftIO $ placeAtomically cachePath timeStamp $ \stagingPath -> do
    encodeFile (toFilePath stagingPath) cache

loadDefinitionCache :: Handle -> Target -> Source.Source -> App (Maybe Cache.DefinitionCache)
loadDefinitionCache h t source = do
  cachePath <- Path.getDefinitionCachePath (pathHandle h) t source
  hasCache <- doesFileExist cachePath
  if not hasCache
    then do
      liftIO $ Logger.report (loggerHandle h) $ "Cache miss: " <> renderSource source <> " (cache file is missing)"
      return Nothing
    else do
      artifactTime <- Artifact.lookupOrCritical (artifactHandle h) (Source.sourceFilePath source)
      case A.definitionCacheTime artifactTime of
        Nothing -> do
          liftIO $ Logger.report (loggerHandle h) $ "Cache miss: " <> renderSource source <> " (cache is stale)"
          return Nothing
        _ -> do
          dataOrErr <-
            liftIO $ Reuse.rememberDefinitionCache (reuseHandle h) cachePath $ fmap (fmap snd) $ decodeRecordedDefinitionCache cachePath
          case dataOrErr of
            Left _ -> do
              liftIO $ Logger.report (loggerHandle h) $ "Cache miss: " <> renderSource source <> " (cache file is invalid and will be removed)"
              removeFile cachePath
              return Nothing
            Right content -> do
              liftIO $ Logger.report (loggerHandle h) $ "Cache hit: " <> renderSource source
              cache <- liftIO $ Cache.extend (termTraceHandle h) content
              return $ Just cache

decodeRecordedDefinitionCache :: Path Abs File -> IO (Either (ByteOffset, String) ([Int64], Cache.LowDefinitionCache))
decodeRecordedDefinitionCache cachePath =
  decodeFileOrFail (toFilePath cachePath)

renderSource :: Source.Source -> T.Text
renderSource source =
  T.pack $ toFilePath $ Source.sourceFilePath source

loadCompletionCacheOptimistically :: Path Abs File -> App (Maybe Cache.CompletionCache)
loadCompletionCacheOptimistically cachePath = do
  hasCache <- doesFileExist cachePath
  if not hasCache
    then return Nothing
    else do
      dataOrErr <- liftIO $ decodeFileOrFail (toFilePath cachePath)
      case dataOrErr of
        Left _ -> do
          removeFile cachePath
          return Nothing
        Right content ->
          return $ Just content

loadLocationCache :: Path.Handle -> Target -> Source.Source -> App (Maybe Cache.LocationCache)
loadLocationCache h t source = do
  cachePath <- Path.getLocationCachePath h t source
  hasCache <- doesFileExist cachePath
  if not hasCache
    then return Nothing
    else do
      dataOrErr <- liftIO $ decodeFileOrFail (toFilePath cachePath)
      case dataOrErr of
        Left _ -> do
          removeFile cachePath
          return Nothing
        Right content ->
          return $ Just content

needsCompilation :: Handle -> [OK.OutputKind] -> Source.Source -> App Bool
needsCompilation h outputKindList source = do
  artifactTime <- Artifact.lookupOrCritical (artifactHandle h) (Source.sourceFilePath source)
  return $ not $ isCompilationSkippable artifactTime outputKindList

isEntryPointCompilationSkippable :: Path.Handle -> MainTarget -> [OK.OutputKind] -> App Bool
isEntryPointCompilationSkippable h target outputKindList = do
  case outputKindList of
    [] ->
      return True
    kind : rest -> do
      (_, outputPath) <- Path.getOutputPathForEntryPoint h kind target
      b <- doesFileExist outputPath
      if b
        then isEntryPointCompilationSkippable h target rest
        else return False

invalidate :: Path.Handle -> Target -> Source.Source -> App ()
invalidate h t source = do
  cachePath <- Path.getDefinitionCachePath h t source
  hasCache <- doesFileExist cachePath
  if not hasCache
    then return ()
    else removeFile cachePath

isCompilationSkippable ::
  A.ArtifactTime ->
  [OK.OutputKind] ->
  Bool
isCompilationSkippable artifactTime outputKindList =
  case outputKindList of
    [] ->
      True
    kind : rest -> do
      case kind of
        OK.LLVM -> do
          let b1 = isJust $ A.llvmTime artifactTime
          let b2 = isCompilationSkippable artifactTime rest
          b1 && b2
        OK.Object -> do
          let b1 = isJust $ A.objectTime artifactTime
          let b2 = isCompilationSkippable artifactTime rest
          b1 && b2
