module Logger.Handle
  ( Handle (..),
    _formatNominalDiffTime,
    setModuleDir,
  )
where

import Console.Handle qualified as Console
import Data.IORef
import Data.Text qualified as T
import Data.Time
import Path (Abs, Dir, Path, toFilePath)
import Text.Printf (printf)

data Handle = InternalHandle
  { _consoleHandle :: Console.Handle,
    _baseTime :: UTCTime,
    _moduleDirRef :: IORef T.Text
  }

_formatNominalDiffTime :: NominalDiffTime -> String
_formatNominalDiffTime t =
  printf "%.6f" (realToFrac t :: Double)

setModuleDir :: Handle -> Path Abs Dir -> IO ()
setModuleDir h moduleDir =
  writeIORef (_moduleDirRef h) $ T.pack $ toFilePath moduleDir
