module Command.Get.Get
  ( Handle,
    new,
    get,
  )
where

import App.App (App)
import App.Run (raiseError')
import Command.Common.Check qualified as Check
import Command.Common.Clean qualified as Clean
import Command.Common.Fetch qualified as Fetch
import CommandParser.Config.Get
import Control.Monad
import Kernel.Common.CreateGlobalHandle qualified as Global
import Kernel.Common.Handle.Global.Env qualified as Env
import Kernel.Common.Module qualified as M
import Kernel.Common.ModuleURL qualified as MU
import Kernel.Common.ProcessContext (ProcessContext)
import Prelude hiding (log)

data Handle = Handle
  { fetchHandle :: Fetch.Handle,
    envHandle :: Env.Handle,
    cleanHandle :: Clean.Handle,
    checkHandle :: Check.Handle,
    processContext :: ProcessContext
  }

new ::
  Global.Handle ->
  IO Handle
new globalHandle = do
  let envHandle = Global.envHandle globalHandle
  let fetchHandle = Fetch.new globalHandle
  let checkHandle = Check.new globalHandle
  cleanHandle <- Clean.new globalHandle
  let processContext = Global.getProcessContext globalHandle
  return $ Handle {..}

get :: Handle -> Config -> App ()
get h cfg = do
  M.ensureNotInDependencyDir (Env.getMainModule (envHandle h))
  url <- either raiseError' return $ MU.fromText $ moduleURLText cfg
  Clean.clean (cleanHandle h)
  Fetch.insertDependency (fetchHandle h) (moduleAliasText cfg) url
  h' <- Global.new (processContext h) Nothing Nothing
  void $ Check.checkAllOrFail (Check.new h') Nothing
