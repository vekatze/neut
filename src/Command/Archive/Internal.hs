module Command.Archive.Internal
  ( Handle,
    new,
    archive,
  )
where

import App.App (App)
import App.Run (raiseError')
import Command.Archive.ArchiveVersion.ArchiveVersion qualified as AV
import Command.Archive.Module.GetArchivePath (getArchivePath)
import Command.Common.SaveModule qualified as SaveModule
import Control.Monad
import Control.Monad.IO.Class (MonadIO (liftIO))
import Data.Text qualified as T
import Ens.Ens qualified as E
import Kernel.Common.Const (moduleFile)
import Kernel.Common.Handle.Global.Env qualified as Env
import Kernel.Common.Module
import Language.Common.ModuleDigest qualified as MD
import Logger.Handle qualified as Logger
import Logger.Print qualified as Logger
import Path
import Path.Archive (writeArchive)
import Path.IO
import Path.SomePath (SomePath)
import System.FilePath qualified as FP
import Prelude hiding (log)

data Handle = Handle
  { saveModuleHandle :: SaveModule.Handle,
    envHandle :: Env.Handle,
    loggerHandle :: Logger.Handle
  }

new :: SaveModule.Handle -> Env.Handle -> Logger.Handle -> Handle
new saveModuleHandle envHandle loggerHandle = do
  Handle {..}

archive :: Handle -> AV.ArchiveVersion -> E.FullEns -> Path Abs Dir -> [SomePath Rel] -> App ()
archive h archiveVersion fullEns moduleRootDir contents = do
  withSystemTempDir "archive" $ \tempRootDir -> do
    SaveModule.save (saveModuleHandle h) (tempRootDir </> moduleFile) fullEns
    copyModuleContents tempRootDir moduleRootDir contents
    (_, files) <- listDirRecurRel tempRootDir
    let mainModule = Env.getMainModule (envHandle h)
    outputPath <- getNewArchivePath mainModule archiveVersion
    archiveBytes <- writeArchive tempRootDir files outputPath
    let digest = MD.fromByteString archiveBytes
    let archiveNote = "Created an archive: " <> AV.reify archiveVersion <> " (" <> MD.reify digest <> ")"
    liftIO $ Logger.printNote' (loggerHandle h) archiveNote

copyModuleContents :: Path Abs Dir -> Path Abs Dir -> [SomePath Rel] -> App ()
copyModuleContents tempRootDir moduleRootDir contents = do
  forM_ contents $ \content -> do
    case content of
      Left dirPath -> do
        ensureNotSymlink moduleRootDir dirPath
        (dirs, files) <- listDirRecurRel (moduleRootDir </> dirPath)
        mapM_ (ensureNotSymlink moduleRootDir . (dirPath </>)) dirs
        mapM_ (ensureNotSymlink moduleRootDir . (dirPath </>)) files
        copyDirRecur (moduleRootDir </> dirPath) (tempRootDir </> dirPath)
      Right filePath -> do
        ensureNotSymlink moduleRootDir filePath
        ensureDir $ parent $ tempRootDir </> filePath
        copyFile (moduleRootDir </> filePath) (tempRootDir </> filePath)

ensureNotSymlink :: Path Abs Dir -> Path Rel t -> App ()
ensureNotSymlink moduleRootDir path = do
  pathIsSymlink <- isSymlink $ moduleRootDir </> path
  when pathIsSymlink $ do
    let pathText = T.pack (FP.dropTrailingPathSeparator $ toFilePath path)
    raiseError' $ "Archived files must not be symbolic links, but found: " <> pathText

getNewArchivePath :: MainModule -> AV.ArchiveVersion -> App (Path Abs File)
getNewArchivePath mainModule archiveVersion = do
  let targetModule = extractModule mainModule
  ensureDir $ getArchiveDir targetModule
  archiveFile <- getArchivePath targetModule archiveVersion
  archiveExists <- doesFileExist archiveFile
  when archiveExists $ do
    raiseError' $ "The archive `" <> AV.reify archiveVersion <> "` already exists"
  return archiveFile
