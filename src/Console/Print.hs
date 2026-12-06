module Console.Print
  ( printStdErr,
  )
where

import Console.Handle
import Console.Text qualified as CT
import Data.ByteString qualified as B
import Data.Text.Encoding
import System.IO hiding (Handle)

printStdErr :: Handle -> CT.Text -> IO ()
printStdErr h l = do
  let l' = if shouldColorizeStderr h then CT._unpackWithSGR l else CT._unpackWithoutSGR l
  B.hPutStr stderr $ encodeUtf8 l'
