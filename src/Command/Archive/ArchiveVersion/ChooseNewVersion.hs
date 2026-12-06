module Command.Archive.ArchiveVersion.ChooseNewVersion (chooseNewVersion) where

import App.App (App)
import Command.Archive.ArchiveVersion.ArchiveVersion qualified as AV
import Command.Archive.Module.GetExistingVersions
import Control.Monad
import Kernel.Common.Module (MainModule)
import Prelude hiding (log)

chooseNewVersion :: MainModule -> App AV.ArchiveVersion
chooseNewVersion mainModule = do
  existingVersions <- getExistingVersions mainModule
  case existingVersions of
    [] -> do
      return AV.initialVersion
    v : vs ->
      return $ AV.increment $ AV.getNewestVersion vs v
