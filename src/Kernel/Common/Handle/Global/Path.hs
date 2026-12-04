module Kernel.Common.Handle.Global.Path
  ( Handle (..),
    new,
    ensureNotInDependencyDir,
    getBaseName,
    getExecutableOutputPath,
    getForeignDir,
    getForeignInputRecordPath,
    getAllocatorDir,
    getLtoCacheDir,
    getBuildDir,
    getExpandedClangOptionPath,
    getLinkResponseFilePath,
    getInstallDir,
    sourceToOutputPath,
    getDefinitionCachePath,
    getCompletionCachePath,
    getLocationCachePath,
    attachOutputPath,
    getOutputPathForEntryPoint,
    getLatestModificationTime,
    getEarliestModificationTime,
    unrollPath,
    ensureNotFile,
  )
where

import App.App (App)
import App.Run (raiseError')
import Control.Comonad.Cofree
import Control.Exception (IOException, try)
import Control.Monad (unless, when)
import Control.Monad.IO.Class
import Data.ByteString.UTF8 qualified as B
import Data.IORef
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Data.Time
import Ens.Ens qualified as E
import Ens.ToDoc qualified as E
import Kernel.Common.Allocator qualified as Allocator
import Kernel.Common.ClangOption qualified as CL
import Kernel.Common.Const
import Kernel.Common.Handle.Global.Platform qualified as Platform
import Kernel.Common.Module
import Kernel.Common.Module qualified as M
import Kernel.Common.OutputKind qualified as OK
import Kernel.Common.Platform qualified as PF
import Kernel.Common.Source qualified as Src
import Kernel.Common.Target qualified as Target
import Kernel.Common.TargetConfig qualified as TC
import Language.Common.Digest
import Language.Common.ModuleID qualified as MID
import Logger.Handle qualified as Logger
import Path (Abs, Dir, File, Path, (</>))
import Path qualified as P
import Path.IO qualified as P
import Path.Read (readTextFromPath)
import System.Directory qualified as Dir
import System.FilePath qualified as FP

data Handle = Handle
  { _mainModule :: MainModule,
    _buildSignatureRef :: IORef (Maybe String),
    _loggerHandle :: Logger.Handle,
    _platformHandle :: Platform.Handle
  }

new :: MainModule -> Platform.Handle -> Logger.Handle -> IO Handle
new _mainModule _platformHandle _loggerHandle = do
  _buildSignatureRef <- newIORef Nothing
  return $ Handle {..}

getBaseName :: Path Abs File -> App T.Text
getBaseName path = do
  let dirPath = P.parent path
  filename <- P.stripProperPrefix dirPath path
  return $ T.replace archiveFileExtension "" $ T.pack $ P.toFilePath filename

ensureNotInDependencyDir :: MainModule -> App ()
ensureNotInDependencyDir mainModule = do
  case moduleID (extractModule mainModule) of
    MID.Library _ ->
      raiseError' "This command cannot be used under a dependency directory"
    _ ->
      return ()

getExecutableOutputPath :: Handle -> Target.MainTarget -> App (Path Abs File)
getExecutableOutputPath h targetOrZen = do
  let m = extractModule $ _mainModule h
  case targetOrZen of
    Target.Named target _ -> do
      executableDir <- getExecutableDir h (Target.Main targetOrZen) m
      P.resolveFile executableDir $ T.unpack target
    Target.Zen path _ -> do
      zenExecutableDir <- getZenExecutableDir h (Target.Main targetOrZen) m
      relPath <- getRelPathFromSourceDir m path
      (relPathWithoutExtension, _) <- P.splitExtension relPath
      zenPath <- P.addExtension ".zen" relPathWithoutExtension
      return $ zenExecutableDir </> zenPath

getBuildDir :: Handle -> Target.Target -> Module -> App (Path Abs Dir)
getBuildDir h t someModule = do
  baseBuildDir <- Platform.getBaseBuildDir (Platform.getTargetPlatform (_platformHandle h)) someModule
  buildSignature <- getBuildSignature h t
  buildPrefix <- P.parseRelDir $ "build-" ++ buildSignature
  return $ baseBuildDir </> buildPrefix

getBuildSignature :: Handle -> Target.Target -> App String
getBuildSignature h t = do
  sigCache <- liftIO $ readIORef (_buildSignatureRef h)
  case sigCache of
    Just sig -> do
      return sig
    Nothing -> do
      let toolchainDigest = Platform.getToolchainDigest (_platformHandle h)
      let pairText = PF.reifyPair (Platform.getPlatformPair (_platformHandle h))
      let mainModule = extractModule $ _mainModule h
      TC.TargetConfig {allocator, clangOption} <- getTargetConfig t mainModule
      moduleEns' <- readTextFromPath (moduleLocation mainModule)
      let ens =
            E.dictFromList
              _m
              [ ("platform", _m :< E.String pairText),
                ("target-triple", _m :< E.String (T.pack $ Platform.getClangTargetTriple (_platformHandle h))),
                ("toolchain-digest", _m :< E.String toolchainDigest),
                ("allocator", _m :< E.String (Allocator.toText allocator)),
                ("compile-option", _m :< E.String (T.unwords $ CL.compileOption clangOption)),
                ("link-option", _m :< E.String (T.unwords $ CL.linkOption clangOption)),
                ("module-configuration", _m :< E.String moduleEns')
              ]
      let sig = B.toString $ hashAndEncode $ B.fromString $ T.unpack $ E.toText $ E.inject ens
      liftIO $ writeIORef (_buildSignatureRef h) $ Just sig
      return sig

getTargetConfig :: Target.Target -> Module -> App TC.TargetConfig
getTargetConfig t someModule =
  case t of
    Target.Main (Target.Named name _) ->
      case findTargetConfig someModule name of
        Just targetConfig ->
          return targetConfig
        Nothing ->
          raiseError' $ "No such target is defined: `" <> name <> "`"
    Target.Main mainTarget@(Target.Zen {}) ->
      return $ Target.getTargetConfig mainTarget
    Target.WholeModule ->
      return TC.emptyTargetConfig
    Target.SingleSource _ ->
      return TC.emptyTargetConfig

getArtifactDir :: Handle -> Target.Target -> Module -> App (Path Abs Dir)
getArtifactDir h t someModule = do
  buildDir <- getBuildDir h t someModule
  return $ buildDir </> artifactRelDir

getForeignInputRecordPath :: Handle -> Target.Target -> Module -> App (Path Abs File)
getForeignInputRecordPath h t someModule = do
  buildDir <- getBuildDir h t someModule
  return $ buildDir </> foreignInputRelFile

getForeignDir :: Handle -> Target.Target -> Module -> App (Path Abs Dir)
getForeignDir h t someModule = do
  buildDir <- getBuildDir h t someModule
  return $ buildDir </> foreignRelDir

getAllocatorDir :: Handle -> Target.Target -> Module -> App (Path Abs Dir)
getAllocatorDir h t someModule = do
  buildDir <- getBuildDir h t someModule
  let allocatorDir = buildDir </> allocatorRelDir
  P.ensureDir allocatorDir
  return allocatorDir

getExpandedClangOptionPath :: Handle -> Target.Target -> Module -> App (Path Abs File)
getExpandedClangOptionPath h t someModule = do
  buildDir <- getBuildDir h t someModule
  P.resolveFile buildDir "clang-option.ens"

getLtoCacheDir :: Handle -> Target.Target -> Module -> App (Path Abs Dir)
getLtoCacheDir h t someModule = do
  buildDir <- getBuildDir h t someModule
  let ltoCacheDir = buildDir </> ltoRelDir
  P.ensureDir ltoCacheDir
  return ltoCacheDir

getLinkResponseFilePath :: Handle -> Target.MainTarget -> App (Path Abs File)
getLinkResponseFilePath h mainTarget = do
  let mainModule = extractModule $ _mainModule h
  relativeResponseFilePath <-
    case mainTarget of
      Target.Named target _ ->
        P.parseRelFile $ T.unpack target
      Target.Zen path _ -> do
        relPath <- getRelPathFromSourceDir mainModule path
        (relPathWithoutExtension, _) <- P.splitExtension relPath
        return relPathWithoutExtension
  linkDir <- getLinkDir h (Target.Main mainTarget) mainModule
  responseFilePath <- P.addExtension ".rsp" $ linkDir </> relativeResponseFilePath
  P.ensureDir $ P.parent responseFilePath
  return responseFilePath

getLinkDir :: Handle -> Target.Target -> Module -> App (Path Abs Dir)
getLinkDir h t someModule = do
  buildDir <- getBuildDir h t someModule
  let linkDir = buildDir </> linkRelDir
  P.ensureDir linkDir
  return linkDir

getEntryDir :: Handle -> Target.Target -> Module -> App (Path Abs Dir)
getEntryDir h t someModule = do
  buildDir <- getBuildDir h t someModule
  return $ buildDir </> entryRelDir

getExecutableDir :: Handle -> Target.Target -> Module -> App (Path Abs Dir)
getExecutableDir h t someModule = do
  buildDir <- getBuildDir h t someModule
  return $ buildDir </> executableRelDir

getZenExecutableDir :: Handle -> Target.Target -> Module -> App (Path Abs Dir)
getZenExecutableDir h t someModule = do
  buildDir <- getBuildDir h t someModule
  return $ buildDir </> zenRelDir </> executableRelDir

getZenEntryDir :: Handle -> Target.Target -> Module -> App (Path Abs Dir)
getZenEntryDir h t someModule = do
  buildDir <- getBuildDir h t someModule
  return $ buildDir </> zenRelDir </> entryRelDir

sourceToOutputPath :: Handle -> Target.Target -> OK.OutputKind -> Src.Source -> App (Path Abs File)
sourceToOutputPath h t kind source = do
  artifactDir <- getArtifactDir h t $ Src.sourceModule source
  relPath <- Src.getRelPathFromSourceDir source
  (relPathWithoutExtension, _) <- P.splitExtension relPath
  attachExtension (artifactDir </> relPathWithoutExtension) kind

getDefinitionCachePath :: Handle -> Target.Target -> Src.Source -> App (Path Abs File)
getDefinitionCachePath h t =
  getCachePath h t ".def"

getCompletionCachePath :: Handle -> Target.Target -> Src.Source -> App (Path Abs File)
getCompletionCachePath h t =
  getCachePath h t ".cmp"

getLocationCachePath :: Handle -> Target.Target -> Src.Source -> App (Path Abs File)
getLocationCachePath h t =
  getCachePath h t ".loc"

getCachePath :: Handle -> Target.Target -> String -> Src.Source -> App (Path Abs File)
getCachePath h t extension source = do
  artifactDir <- getArtifactDir h t $ Src.sourceModule source
  relPath <- Src.getRelPathFromSourceDir source
  (relPathWithoutExtension, _) <- P.splitExtension relPath
  P.addExtension extension (artifactDir </> relPathWithoutExtension)

attachOutputPath :: Handle -> Target.Target -> OK.OutputKind -> Src.Source -> App (OK.OutputKind, Path Abs File)
attachOutputPath h t outputKind source = do
  outputPath <- sourceToOutputPath h t outputKind source
  return (outputKind, outputPath)

getOutputPathForEntryPoint ::
  Handle ->
  OK.OutputKind ->
  Target.MainTarget ->
  App (OK.OutputKind, Path Abs File)
getOutputPathForEntryPoint h kind mainTarget = do
  let mainModule = extractModule $ _mainModule h
  case mainTarget of
    Target.Named target _ -> do
      entryDir <- getEntryDir h (Target.Main mainTarget) mainModule
      relPath <- P.parseRelFile $ T.unpack target
      outputPath <- attachExtension (entryDir </> relPath) kind
      return (kind, outputPath)
    Target.Zen path _ -> do
      zenEntryDir <- getZenEntryDir h (Target.Main mainTarget) mainModule
      relPath <- getRelPathFromSourceDir mainModule path
      (relPathWithoutExtension, _) <- P.splitExtension relPath
      outputPath <- attachExtension (zenEntryDir </> relPathWithoutExtension) kind
      return (kind, outputPath)

getInstallDir :: FilePath -> App (Path Abs Dir)
getInstallDir filePath = do
  path <- P.resolveDir' filePath
  ensureNotFile "The install destination" path
  P.ensureDir path
  return path

ensureNotFile :: T.Text -> Path Abs Dir -> App ()
ensureNotFile description path = do
  isDir <- P.doesDirExist path
  unless isDir $ do
    let pathString = FP.dropTrailingPathSeparator $ P.toFilePath path
    exists <- liftIO $ Dir.doesPathExist pathString
    when exists $ do
      raiseError' $ description <> " is not a directory: " <> T.pack pathString

getLatestModificationTime :: [M.SomePath Abs] -> App (Maybe UTCTime)
getLatestModificationTime =
  aggregateModificationTime maximum

getEarliestModificationTime :: [M.SomePath Abs] -> App (Maybe UTCTime)
getEarliestModificationTime =
  aggregateModificationTime minimum

aggregateModificationTime :: (NE.NonEmpty UTCTime -> UTCTime) -> [M.SomePath Abs] -> App (Maybe UTCTime)
aggregateModificationTime aggregate pathList = do
  timeListOrNone <- fmap sequence $ mapM getModificationTimeOrNone pathList
  return $ aggregate <$> (timeListOrNone >>= NE.nonEmpty)

getModificationTimeOrNone :: M.SomePath Abs -> App (Maybe UTCTime)
getModificationTimeOrNone path = do
  exists <- either P.doesDirExist P.doesFileExist path
  if exists
    then Just <$> either P.getModificationTime P.getModificationTime path
    else return Nothing

unrollPath :: M.SomePath Abs -> IO [M.SomePath Abs]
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

attachExtension :: Path Abs File -> OK.OutputKind -> App (Path Abs File)
attachExtension file kind =
  case kind of
    OK.LLVM -> do
      P.addExtension ".ll" file
    OK.Object -> do
      P.addExtension ".o" file
