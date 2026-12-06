module Path.SomePath
  ( SomePath,
    attachPrefixPath,
    unrollPath,
    getLatestModificationTime,
    getEarliestModificationTime,
  )
where

import App.App (App)
import Control.Exception (IOException, try)
import Data.List.NonEmpty qualified as NE
import Data.Time
import Path
import Path.IO qualified as P

type SomePath a =
  Either (Path a Dir) (Path a File)

attachPrefixPath :: Path Abs Dir -> SomePath Rel -> SomePath Abs
attachPrefixPath baseDirPath path =
  case path of
    Left dirPath ->
      Left $ baseDirPath </> dirPath
    Right filePath ->
      Right $ baseDirPath </> filePath

unrollPath :: SomePath Abs -> IO [SomePath Abs]
unrollPath path = do
  case path of
    Left dirPath -> do
      contentOrError <- try $ P.listDirRecur dirPath
      case contentOrError of
        Left (_ :: IOException) ->
          return [path]
        Right (dirList, fileList) ->
          return $ path : map Left dirList ++ map Right fileList
    Right _ ->
      return [path]

getLatestModificationTime :: [SomePath Abs] -> App (Maybe UTCTime)
getLatestModificationTime =
  aggregateModificationTime maximum

getEarliestModificationTime :: [SomePath Abs] -> App (Maybe UTCTime)
getEarliestModificationTime =
  aggregateModificationTime minimum

aggregateModificationTime :: (NE.NonEmpty UTCTime -> UTCTime) -> [SomePath Abs] -> App (Maybe UTCTime)
aggregateModificationTime aggregate pathList = do
  timeListOrNone <- fmap sequence $ mapM getModificationTimeOrNone pathList
  return $ aggregate <$> (timeListOrNone >>= NE.nonEmpty)

getModificationTimeOrNone :: SomePath Abs -> App (Maybe UTCTime)
getModificationTimeOrNone path = do
  exists <- either P.doesDirExist P.doesFileExist path
  if exists
    then Just <$> either P.getModificationTime P.getModificationTime path
    else return Nothing
