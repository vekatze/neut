module Kernel.Common.ProcessContext (ProcessContext (..)) where

import Console.Handle qualified as Console
import Kernel.Common.Handle.Global.Reuse qualified as Reuse
import Kernel.Common.LocalArchive qualified as LocalArchive
import Logger.Handle qualified as Logger

data ProcessContext = ProcessContext
  { consoleHandle :: Console.Handle,
    loggerHandle :: Logger.Handle,
    reuseHandle :: Reuse.Handle,
    localArchiveMap :: LocalArchive.LocalArchiveMap
  }
