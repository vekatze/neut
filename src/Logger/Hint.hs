module Logger.Hint
  ( Hint (..),
    SavedHint (..),
    Line,
    Column,
    Loc,
    newHint,
    blur,
    internalHint,
    newSourceHint,
    fakeLoc,
    showFilePos,
    showFilePosRelative,
  )
where

import Data.Binary
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Path

type Line =
  Int

type Column =
  Int

type Loc =
  (Line, Column)

data Hint = Hint
  { hintFilePath :: FilePath,
    hintLocation :: Loc,
    hintShouldSaveLocation :: Bool
  }

instance Binary Hint where
  put _ =
    return ()
  get =
    return internalHint

instance Show Hint where
  show _ =
    "_"

instance Ord Hint where
  _ `compare` _ = EQ

instance Eq Hint where
  _ == _ = True

newtype SavedHint = SavedHint Hint

instance Show SavedHint where
  show (SavedHint m) = show m

instance Binary SavedHint where
  put (SavedHint val) = do
    put $ hintFilePath val
    put $ hintLocation val
    put $ hintShouldSaveLocation val
  get = do
    SavedHint <$> (Hint <$> get <*> get <*> get)

newHint :: Int -> Int -> FilePath -> Hint
newHint l c path =
  Hint
    { hintFilePath = path,
      hintLocation = (l, c),
      hintShouldSaveLocation = True
    }

blur :: Hint -> Hint
blur m =
  m {hintShouldSaveLocation = False}

internalHint :: Hint
internalHint =
  Hint
    { hintFilePath = "",
      hintLocation = (1, 1),
      hintShouldSaveLocation = False
    }

newSourceHint :: Path Abs File -> Hint
newSourceHint path =
  newHint 1 1 $ toFilePath path

fakeLoc :: Loc
fakeLoc =
  (1, 1)

showFilePos :: Hint -> String
showFilePos (Hint {hintFilePath, hintLocation = (l, c)}) =
  hintFilePath ++ ":" ++ show l ++ ":" ++ show c

showFilePosRelative :: T.Text -> Hint -> T.Text
showFilePosRelative moduleDir (Hint {hintFilePath, hintLocation = (l, c)}) = do
  let filePath = T.pack hintFilePath
  let filePath' = fromMaybe filePath (T.stripPrefix moduleDir filePath)
  filePath' <> ":" <> T.pack (show l) <> ":" <> T.pack (show c)
