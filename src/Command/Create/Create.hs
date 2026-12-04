module Command.Create.Create
  ( Handle,
    new,
    create,
  )
where

import App.App (App)
import Command.Common.Check qualified as Check
import Command.Common.Fetch qualified as Fetch
import Command.Common.SaveModule qualified as SaveModule
import Command.Create.Internal qualified as Create
import CommandParser.Config.Create
import Console.Handle qualified as Console
import Control.Monad
import Control.Monad.IO.Class (MonadIO (liftIO))
import Kernel.Common.CreateGlobalHandle qualified as Global
import Kernel.Common.Handle.Global.Platform qualified as Platform
import Kernel.Common.Handle.Global.Reuse qualified as Reuse
import Kernel.Common.LocalArchive qualified as LocalArchive
import Kernel.Common.PlatformRule (defaultPlatformPattern)
import Logger.Handle qualified as Logger

data Handle = Handle
  { createHandle :: Create.Handle,
    consoleHandle :: Console.Handle,
    loggerHandle :: Logger.Handle,
    localArchiveMap :: LocalArchive.LocalArchiveMap
  }

new :: Console.Handle -> Logger.Handle -> SaveModule.Handle -> LocalArchive.LocalArchiveMap -> App Handle
new consoleHandle loggerHandle saveModuleHandle localArchiveMap = do
  host <- Platform.detectHost
  platformHandle <- Platform.new loggerHandle host defaultPlatformPattern
  createHandle <- liftIO $ Create.new saveModuleHandle loggerHandle platformHandle
  return $ Handle {..}

create :: Handle -> Config -> App ()
create h cfg = do
  newModule <- Create.prepareNewModule (moduleName cfg) (targetName cfg)
  coreLocation <- Fetch.getCoreLocation
  Create.createNewProject (createHandle h) newModule
  let newGlobalHandle =
        Global.new
          (consoleHandle h)
          (loggerHandle h)
          (localArchiveMap h)
          Reuse.disabled
          (Just $ Create.getNewModuleFilePath newModule)
          Nothing
  h' <- newGlobalHandle
  Fetch.insertCoreDependency (Fetch.new h') coreLocation
  h'' <- newGlobalHandle
  void $ Check.checkAllOrFail (Check.new h'') Nothing
