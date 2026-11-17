module Command.Archive.PackageVersion.Reflect (reflect) where

import App.App (App)
import App.Run (raiseError')
import Command.Archive.Module.GetExistingVersions
import Command.Archive.PackageVersion.PackageVersion qualified as PV
import Control.Monad
import Data.Maybe
import Data.Text qualified as T
import Kernel.Common.Module
import Prelude hiding (log)

reflect :: MainModule -> T.Text -> App PV.PackageVersion
reflect mainModule versionText = do
  case PV.reflect versionText of
    Nothing
      | Just _ <- PV.readComponents versionText ->
          raiseError' "The version must contain a non-zero component"
      | otherwise ->
          raiseError' "The version must be a dot-separated sequence of non-negative integers without leading zeros"
    Just packageVersion -> do
      ensureNewVersionSanity mainModule packageVersion
      return packageVersion

ensureNewVersionSanity :: MainModule -> PV.PackageVersion -> App ()
ensureNewVersionSanity targetModule newVersion = do
  existingVersions <- getExistingVersions targetModule
  unless (PV.isValidNewVersion newVersion existingVersions) $
    raiseError' "A new version must be the newest one in a major release"
