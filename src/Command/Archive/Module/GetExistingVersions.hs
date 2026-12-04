module Command.Archive.Module.GetExistingVersions (getExistingVersions) where

import App.App (App)
import Command.Archive.ArchiveVersion.ArchiveVersion qualified as AV
import Data.List qualified as List
import Data.Maybe
import Data.Text qualified as T
import Kernel.Common.Const (archiveFileExtension)
import Kernel.Common.Module
import Path
import Path.IO

getExistingVersions :: MainModule -> App [AV.ArchiveVersion]
getExistingVersions mainModule = do
  let archiveDir = getArchiveDir $ extractModule mainModule
  b <- doesDirExist archiveDir
  if not b
    then return []
    else do
      (_, archiveFiles) <- listDir archiveDir
      basenameList <- mapM getBaseName archiveFiles
      return $ List.sortBy AV.compareVersion $ mapMaybe AV.reflect basenameList

getBaseName :: Path Abs File -> App T.Text
getBaseName path = do
  let dirPath = parent path
  fileName <- stripProperPrefix dirPath path
  return $ T.replace archiveFileExtension "" $ T.pack $ toFilePath fileName
