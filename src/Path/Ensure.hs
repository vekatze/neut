module Path.Ensure
  ( ensureFileExistence,
    ensureFileExistence',
    ensureSourceFileExistence,
    ensureNotFile,
  )
where

import App.App (App)
import App.Run (raiseError, raiseError')
import Control.Monad (unless, when)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Data.Text qualified as T
import Logger.Hint
import Path
import Path.IO
import System.Directory qualified as Dir
import System.FilePath qualified as FP

ensureFileExistence :: Path Abs File -> Hint -> App ()
ensureFileExistence path m = do
  _ensureFileExistence path (Just m) $ "No such file exists: " <> T.pack (toFilePath path)

ensureFileExistence' :: Path Abs File -> App ()
ensureFileExistence' path = do
  _ensureFileExistence path Nothing $ "No such file exists: " <> T.pack (toFilePath path)

ensureSourceFileExistence :: Path Abs File -> Hint -> T.Text -> App ()
ensureSourceFileExistence path m locator = do
  _ensureFileExistence path (Just m) $ "No such source file exists: " <> locator

_ensureFileExistence :: Path Abs File -> Maybe Hint -> T.Text -> App ()
_ensureFileExistence path mHint message = do
  fileExists <- doesFileExist path
  if fileExists
    then return ()
    else do
      case mHint of
        Just m ->
          raiseError m message
        Nothing ->
          raiseError' message

ensureNotFile :: T.Text -> Path Abs Dir -> App ()
ensureNotFile description path = do
  isDir <- doesDirExist path
  unless isDir $ do
    let pathString = FP.dropTrailingPathSeparator $ toFilePath path
    exists <- liftIO $ Dir.doesPathExist pathString
    when exists $ do
      raiseError' $ description <> " is not a directory: " <> T.pack pathString
