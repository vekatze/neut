module Command.Version.Version (showVersion) where

import Data.Version qualified as V
import Paths_neut

showVersion :: IO ()
showVersion = do
  putStrLn $ V.showVersion version
