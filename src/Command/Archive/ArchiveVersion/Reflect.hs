module Command.Archive.ArchiveVersion.Reflect (reflect) where

import App.App (App)
import App.Run (raiseError')
import Command.Archive.ArchiveVersion.ArchiveVersion qualified as AV
import Command.Archive.Module.GetExistingVersions
import Control.Monad
import Data.Maybe
import Data.Text qualified as T
import Kernel.Common.Module
import Prelude hiding (log)

reflect :: MainModule -> T.Text -> App AV.ArchiveVersion
reflect mainModule versionText = do
  case AV.reflect versionText of
    Nothing
      | Just _ <- AV.readComponents versionText ->
          raiseError' "The version must contain a non-zero component"
      | otherwise ->
          raiseError' "The version must be a dot-separated sequence of non-negative integers without leading zeros"
    Just archiveVersion -> do
      ensureNewVersionSanity mainModule archiveVersion
      return archiveVersion

ensureNewVersionSanity :: MainModule -> AV.ArchiveVersion -> App ()
ensureNewVersionSanity targetModule newVersion = do
  existingVersions <- getExistingVersions targetModule
  unless (AV.isValidNewVersion newVersion existingVersions) $
    raiseError' "A new version must be the newest one in a major release"
