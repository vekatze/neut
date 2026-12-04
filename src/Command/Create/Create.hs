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
import Control.Monad
import Control.Monad.IO.Class (MonadIO (liftIO))
import Kernel.Common.CreateGlobalHandle qualified as Global
import Kernel.Common.Handle.Global.Platform qualified as Platform
import Kernel.Common.PlatformRule (defaultPlatformPattern)
import Kernel.Common.ProcessContext (ProcessContext)
import Kernel.Common.ProcessContext qualified as ProcessContext

data Handle = Handle
  { createHandle :: Create.Handle,
    processContext :: ProcessContext
  }

new :: ProcessContext -> SaveModule.Handle -> App Handle
new processContext saveModuleHandle = do
  let loggerHandle = ProcessContext.loggerHandle processContext
  host <- Platform.detectHost
  platformHandle <- Platform.new loggerHandle host defaultPlatformPattern
  createHandle <- liftIO $ Create.new saveModuleHandle loggerHandle platformHandle
  return $ Handle {..}

create :: Handle -> Config -> App ()
create h cfg = do
  newModule <- Create.prepareNewModule (moduleName cfg) (targetName cfg)
  coreLocation <- Fetch.getCoreLocation
  Create.createNewProject (createHandle h) newModule
  let newGlobalHandle = Global.new (processContext h) (Just $ Create.getNewModuleFilePath newModule) Nothing
  h' <- newGlobalHandle
  Fetch.insertCoreDependency (Fetch.new h') coreLocation
  h'' <- newGlobalHandle
  void $ Check.checkAllOrFail (Check.new h'') Nothing
