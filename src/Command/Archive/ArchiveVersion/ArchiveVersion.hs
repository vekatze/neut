module Command.Archive.ArchiveVersion.ArchiveVersion
  ( ArchiveVersion,
    reflect,
    readComponents,
    reify,
    isValidNewVersion,
    getAntecedents,
    getNewestVersion,
    compareVersion,
    increment,
    initialVersion,
  )
where

import Data.List qualified as List
import Data.Text qualified as T
import Kernel.Common.Const
import Language.Common.Decimal (readDecimal)

type ArchiveVersion =
  (AlphaPrefix, (MajorVersion, [MinorVersion]))

type AlphaPrefix =
  Int

type MajorVersion =
  Integer

type MinorVersion =
  Integer

reflect :: T.Text -> Maybe ArchiveVersion
reflect releaseName = do
  componentList <- readComponents releaseName
  let (zeroList, versionList) = span (== 0) componentList
  (majorVersion, minorVersionList) <- List.uncons versionList
  return (length zeroList, (majorVersion, minorVersionList))

readComponents :: T.Text -> Maybe [Integer]
readComponents releaseName =
  mapM readDecimal $ T.splitOn verSep releaseName

reify :: ArchiveVersion -> T.Text
reify version = do
  T.pack $ List.intercalate (T.unpack verSep) $ map show $ toComponentList version

toComponentList :: ArchiveVersion -> [Integer]
toComponentList (alphaPrefix, (majorVersion, minorVersionList)) =
  replicate alphaPrefix 0 ++ (majorVersion : minorVersionList)

compareVersion :: ArchiveVersion -> ArchiveVersion -> Ordering
compareVersion v1 v2 =
  compare (toComponentList v1) (toComponentList v2)

isValidNewVersion :: ArchiveVersion -> [ArchiveVersion] -> Bool
isValidNewVersion (alphaPrefix, (majorVersion1, minorVersionList1)) vs = do
  let vs' = filter (\(a, (m, _)) -> a == alphaPrefix && m == majorVersion1) vs
  isValidNewVersion' minorVersionList1 $ map (snd . snd) vs'

isValidNewVersion' :: [MinorVersion] -> [[MinorVersion]] -> Bool
isValidNewVersion' newVersion vs =
  case vs of
    [] ->
      True
    existingVersion : rest ->
      existingVersion < newVersion && isValidNewVersion' newVersion rest

getAntecedents :: ArchiveVersion -> [ArchiveVersion] -> [ArchiveVersion]
getAntecedents (alphaPrefix, (majorVersion1, minorVersionList1)) vs = do
  let vs' = filter (\(a, (m, _)) -> a == alphaPrefix && m == majorVersion1) vs
  let antecedentMinorVersionList = filter (< minorVersionList1) $ map (snd . snd) vs'
  map ((alphaPrefix,) . (majorVersion1,)) antecedentMinorVersionList

getNewestVersion :: [ArchiveVersion] -> ArchiveVersion -> ArchiveVersion
getNewestVersion candidates fallback =
  List.foldl' newer fallback candidates

newer :: ArchiveVersion -> ArchiveVersion -> ArchiveVersion
newer v1 v2 =
  case compareVersion v1 v2 of
    LT ->
      v2
    _ ->
      v1

increment :: ArchiveVersion -> ArchiveVersion
increment version = do
  let (alphaPrefix, (majorVersion, minorVersionList)) = version
  case List.unsnoc minorVersionList of
    Just (minorVersionPrefix, lowestMinorVersion) ->
      (alphaPrefix, (majorVersion, minorVersionPrefix ++ [lowestMinorVersion + 1]))
    Nothing ->
      (alphaPrefix, (majorVersion + 1, []))

initialVersion :: ArchiveVersion
initialVersion =
  (1, (1, [0]))
