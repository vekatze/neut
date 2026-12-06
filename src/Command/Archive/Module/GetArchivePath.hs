module Command.Archive.Module.GetArchivePath (getArchivePath) where

import App.App (App)
import Command.Archive.ArchiveVersion.ArchiveVersion qualified as AV
import Data.Text qualified as T
import Kernel.Common.Const (archiveFileExtension)
import Kernel.Common.Module
import Path
import Path.IO

getArchivePath :: Module -> AV.ArchiveVersion -> App (Path Abs File)
getArchivePath targetModule archiveVersion =
  resolveFile (getArchiveDir targetModule) $ T.unpack $ AV.reify archiveVersion <> archiveFileExtension
