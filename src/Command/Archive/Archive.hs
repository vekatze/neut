module Command.Archive.Archive
  ( Handle,
    new,
    archive,
  )
where

import App.App (App)
import Command.Archive.Internal qualified as Archive
import Command.Archive.Module.MakeArchiveEns
import Command.Archive.PackageVersion.ChooseNewVersion qualified as PV
import Command.Archive.PackageVersion.Reflect qualified as PV
import Command.Common.SaveModule qualified as SaveModule
import CommandParser.Config.Archive
import Control.Monad (forM_)
import Data.Containers.ListUtils (nubOrdOn)
import Data.HashMap.Strict qualified as Map
import Kernel.Common.CreateGlobalHandle qualified as Global
import Kernel.Common.Handle.Global.Env qualified as Env
import Kernel.Common.Handle.Global.Path qualified as Path
import Kernel.Common.Module
import Kernel.Common.Module.EnsureDeclaredPathExistence (ensureDeclaredPathExistence)
import Path

data Handle = Handle
  { envHandle :: Env.Handle,
    archiveHandle :: Archive.Handle
  }

new :: Global.Handle -> Handle
new globalHandle = do
  let envHandle = Global.envHandle globalHandle
  let saveModuleHandle = SaveModule.new (Global.loggerHandle globalHandle)
  let archiveHandle = Archive.new saveModuleHandle envHandle (Global.loggerHandle globalHandle)
  Handle {..}

archive :: Handle -> Config -> App ()
archive h cfg = do
  let mainModule = Env.getMainModule (envHandle h)
  Path.ensureNotInDependencyDir mainModule
  packageVersion <-
    maybe (PV.chooseNewVersion mainModule) (PV.reflect mainModule) (getArchiveName cfg)
  archiveEns <- makeArchiveEns packageVersion mainModule
  (moduleRootDir, contents) <- collectModuleFiles (extractModule mainModule)
  Archive.archive (archiveHandle h) packageVersion archiveEns moduleRootDir contents

collectModuleFiles :: Module -> App (Path Abs Dir, [SomePath Rel])
collectModuleFiles someModule = do
  let moduleRootDir = parent $ moduleLocation someModule
  let relModuleSourceDir = Left $ moduleSourceDir someModule
  let foreignContents = nubOrdOn snd $ concatMap input $ getForeignList someModule
  let extraContents = moduleExtraContents someModule
  let staticContents = map (\(m, path) -> (m, Right path)) $ Map.elems $ moduleStaticFiles someModule
  let declaredContents = foreignContents ++ staticContents ++ extraContents
  forM_ declaredContents $ ensureDeclaredPathExistence moduleRootDir
  return (moduleRootDir, relModuleSourceDir : map snd declaredContents)
