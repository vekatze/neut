module Kernel.Common.Module
  ( Module (..),
    MainModule (..),
    getForeignList,
    selectForeign,
    selectZen,
    LocatorName,
    AliasPresetMap,
    Foreign (..),
    Dependency (..),
    TargetName,
    PresetSummary,
    keyAntecedent,
    keyAllocator,
    keyArchive,
    keyBuildOption,
    keyCache,
    keyCompileOption,
    keyDependency,
    keyDigest,
    keyEnablePreset,
    keyExtraContent,
    keyForeign,
    keyForeignInput,
    keyForeignOutput,
    keyForeignLink,
    keyForeignTransitiveLinkOption,
    keyForeignScript,
    keyReductionLimit,
    keyUniversal,
    keyLinkOption,
    keyMain,
    keyExecute,
    keyPlatform,
    keyMirror,
    keyPreset,
    keySource,
    keyStaticFile,
    keyTarget,
    keyZen,
    getSourceDir,
    getTargetPathList,
    getTargetPath,
    getArchiveDir,
    getBaseBuildDir,
    getDependencyDir,
    getAliasDir,
    ensureNotInDependencyDir,
    getAliasListWithEnabledPresets,
    getDigestMap,
    getDigestFromModulePath,
    reifyPresetMap,
    getRelPathFromSourceDir,
    _m,
    getModuleRootDir,
    getRelativePathFromModuleRoot,
    getTarget,
    stylize,
    extractModule,
  )
where

import App.App (App)
import App.Error
import App.Run (raiseError')
import Control.Comonad.Cofree
import Control.Monad
import Control.Monad.Catch
import Data.HashMap.Strict qualified as Map
import Data.List.NonEmpty qualified as NE
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Data.Version qualified as V
import Ens.Ens qualified as E
import Kernel.Common.Const (aliasRelDir, buildRelDir, dependencyRelDir)
import Kernel.Common.ModuleURL (ModuleURL)
import Kernel.Common.Platform qualified as P
import Kernel.Common.PlatformPattern qualified as PP
import Kernel.Common.PlatformRule
import Kernel.Common.Target qualified as Target
import Kernel.Common.TargetConfig
import Language.Common.BaseName qualified as BN
import Language.Common.Const (doubleColon)
import Language.Common.ModuleAlias qualified as MA
import Language.Common.ModuleDigest
import Language.Common.ModuleID qualified as MID
import Language.Common.SourceLocator qualified as SL
import Logger.Hint (Hint, internalHint)
import Path
import Path.SomePath (SomePath)
import Paths_neut (version)
import SyntaxTree.Series qualified as SE
import System.FilePath qualified as FP

type LocatorName =
  T.Text

type PresetMap =
  Map.HashMap LocatorName [BN.BaseName]

type AliasPresetMap =
  Map.HashMap T.Text PresetMap

data Dependency = Dependency
  { dependencyMirrorList :: [ModuleURL],
    dependencyDigest :: ModuleDigest,
    dependencyPresetEnabled :: Bool
  }
  deriving (Show)

data Foreign = Foreign
  { input :: [(Hint, SomePath Rel)],
    output :: [SomePath Rel],
    linkedOutput :: [Path Rel File],
    transitiveLinkOption :: [T.Text],
    script :: [(Hint, T.Text)]
  }
  deriving (Show)

emptyForeign :: Foreign
emptyForeign =
  Foreign
    { input = [],
      output = [],
      linkedOutput = [],
      transitiveLinkOption = [],
      script = []
    }

getForeignList :: Module -> [Foreign]
getForeignList someModule =
  map ruleBody $ moduleForeign someModule

selectForeign :: P.PlatformPair -> Module -> Foreign
selectForeign pair someModule =
  maybe emptyForeign ruleBody $ selectRule (`PP.matches` pair) (moduleForeign someModule)

selectZen :: P.Platform -> Module -> PlatformRule TargetConfig
selectZen host someModule =
  fromMaybe (PlatformRule defaultPlatformPattern emptyTargetConfig) $ selectRule (`PP.matchesHost` host) (moduleZen someModule)

type TargetName =
  T.Text

data Module = Module
  { moduleID :: MID.ModuleID,
    moduleSourceDir :: Path Rel Dir,
    moduleTarget :: Map.HashMap TargetName Target.TargetDefinition,
    moduleZen :: [PlatformRule TargetConfig],
    moduleArchiveDir :: Path Rel Dir,
    moduleCacheDir :: Path Rel Dir,
    moduleDependency :: Map.HashMap MA.ModuleAlias Dependency,
    moduleExtraContents :: [(Hint, SomePath Rel)],
    moduleAntecedents :: [ModuleDigest],
    moduleLocation :: Path Abs File,
    moduleForeign :: [PlatformRule Foreign],
    moduleStaticFiles :: Map.HashMap T.Text (Hint, Path Rel File),
    moduleReductionLimit :: Maybe Int,
    moduleUniversal :: Bool,
    modulePresetMap :: PresetMap
  }
  deriving (Show)

newtype MainModule
  = MainModule Module
  deriving (Show)

extractModule :: MainModule -> Module
extractModule (MainModule m) =
  m

keyArchive :: T.Text
keyArchive =
  "archive"

keyCache :: T.Text
keyCache =
  "cache"

keySource :: T.Text
keySource =
  "source"

keyTarget :: T.Text
keyTarget =
  "target"

keyZen :: T.Text
keyZen =
  "zen"

keyMain :: T.Text
keyMain =
  "main"

keyAllocator :: T.Text
keyAllocator =
  "allocator"

keyPlatform :: T.Text
keyPlatform =
  "platform"

keyExecute :: T.Text
keyExecute =
  "execute"

keyBuildOption :: T.Text
keyBuildOption =
  "build-option"

keyCompileOption :: T.Text
keyCompileOption =
  "compile-option"

keyLinkOption :: T.Text
keyLinkOption =
  "link-option"

keyDependency :: T.Text
keyDependency =
  "dependency"

keyDigest :: T.Text
keyDigest =
  "digest"

keyMirror :: T.Text
keyMirror =
  "mirror"

keyEnablePreset :: T.Text
keyEnablePreset =
  "enable-preset"

keyExtraContent :: T.Text
keyExtraContent =
  "extra-content"

keyAntecedent :: T.Text
keyAntecedent =
  "antecedent"

keyStaticFile :: T.Text
keyStaticFile =
  "static-file"

keyForeign :: T.Text
keyForeign =
  "foreign"

keyForeignInput :: T.Text
keyForeignInput =
  "input"

keyForeignOutput :: T.Text
keyForeignOutput =
  "output"

keyForeignLink :: T.Text
keyForeignLink =
  "link"

keyForeignTransitiveLinkOption :: T.Text
keyForeignTransitiveLinkOption =
  "transitive-link-option"

keyForeignScript :: T.Text
keyForeignScript =
  "script"

keyUniversal :: T.Text
keyUniversal =
  "universal"

keyReductionLimit :: T.Text
keyReductionLimit =
  "reduction-limit"

keyPreset :: T.Text
keyPreset =
  "preset"

getSourceDir :: Module -> Path Abs Dir
getSourceDir someModule =
  getModuleRootDir someModule </> moduleSourceDir someModule

getTargetPathList :: Module -> [Path Abs File]
getTargetPathList someModule = do
  let moduleSourceDir = getSourceDir someModule
  let sourceLocatorList = Map.elems $ moduleTarget someModule
  map ((moduleSourceDir </>) . SL.reify . Target.entryPoint) sourceLocatorList

getTargetPath :: Module -> T.Text -> Maybe (Path Abs File)
getTargetPath someModule target = do
  let moduleSourceDir = getSourceDir someModule
  sourceLocator <- Map.lookup target (moduleTarget someModule)
  return $ moduleSourceDir </> SL.reify (Target.entryPoint sourceLocator)

getArchiveDir :: Module -> Path Abs Dir
getArchiveDir someModule =
  getModuleRootDir someModule </> moduleArchiveDir someModule

getModuleRootDir :: Module -> Path Abs Dir
getModuleRootDir someModule =
  parent $ moduleLocation someModule

ensureNotInDependencyDir :: MainModule -> App ()
ensureNotInDependencyDir mainModule = do
  case moduleID (extractModule mainModule) of
    MID.Library _ ->
      raiseError' "This command cannot be used under a dependency directory"
    _ ->
      return ()

getCacheDir :: Module -> Path Abs Dir
getCacheDir someModule =
  getModuleRootDir someModule </> moduleCacheDir someModule

getBaseBuildDir :: (MonadThrow m) => P.Platform -> Module -> m (Path Abs Dir)
getBaseBuildDir platform someModule = do
  platformPrefix <- parseRelDir $ T.unpack $ P.reifyName platform
  versionDir <- parseRelDir $ "compiler-" ++ V.showVersion version
  return $ getCacheDir someModule </> buildRelDir </> platformPrefix </> versionDir

getDependencyDir :: Module -> Path Abs Dir
getDependencyDir someModule = do
  case moduleID someModule of
    MID.Library _ ->
      parent $ getModuleRootDir someModule
    _ ->
      getCacheDir someModule </> dependencyRelDir

getAliasDir :: Module -> Path Abs Dir
getAliasDir someModule =
  getCacheDir someModule </> aliasRelDir

getRelativePathFromModuleRoot :: Module -> Path Abs File -> T.Text
getRelativePathFromModuleRoot someModule path = do
  let rootDirText = T.pack $ toFilePath $ getModuleRootDir someModule
  let pathText = T.pack $ toFilePath path
  fromMaybe pathText $ T.stripPrefix rootDirText pathText

getDigestMap :: Module -> Map.HashMap ModuleDigest (NE.NonEmpty MA.ModuleAlias)
getDigestMap someModule = do
  let depMap = moduleDependency someModule
  let depList = map (\(alias, dep) -> (dependencyDigest dep, alias)) $ Map.toList depMap
  let groupedDepList = NE.groupBy (\(c1, _) (c2, _) -> c1 == c2) depList
  Map.fromList $ flip map groupedDepList $ \depSummary -> do
    let representative = fst $ NE.head depSummary
    let elems = NE.map snd depSummary
    (representative, elems)

_m :: Hint
_m =
  internalHint

getDigestFromModulePath :: Path Abs File -> MID.ModuleID
getDigestFromModulePath moduleFilePath =
  MID.Library $
    ModuleDigest $
      T.pack $
        FP.dropTrailingPathSeparator $
          toFilePath $
            dirname $
              parent moduleFilePath

getTarget :: Module -> T.Text -> Maybe Target.MainTarget
getTarget someModule targetName = do
  target <- Map.lookup targetName (moduleTarget someModule)
  return $ Target.Named targetName target

stylize :: E.Ens -> Either Error E.Ens
stylize ens = do
  if not $ E.hasKey keyDependency ens
    then return ens
    else do
      (m, depDict) <- E.access keyDependency ens >>= E.toDictionary
      depDict' <- forM depDict $ \(k, dep) -> do
        (mDep, mirrorList) <- E.access keyMirror dep >>= E.toList
        let mirrorList' = SE.nubSeriesBy (\e1 e2 -> E.EqEns e1 == E.EqEns e2) mirrorList
        dep' <- E.put keyMirror (mDep :< E.List mirrorList') dep
        return (k, dep')
      E.put keyDependency (m :< E.Dictionary depDict') ens

getAliasListWithEnabledPresets :: Module -> [MA.ModuleAlias]
getAliasListWithEnabledPresets someModule = do
  let depList = Map.toList $ moduleDependency someModule
  map fst $ filter (\(_, dep) -> dependencyPresetEnabled dep) depList

type PresetSummary =
  [(T.Text, [BN.BaseName])]

reifyPresetMap :: T.Text -> PresetMap -> PresetSummary
reifyPresetMap moduleName presetMap = do
  let presetList = Map.toList presetMap
  flip map presetList $ \(loc, lls) -> do
    (moduleName <> doubleColon <> loc, lls)

getRelPathFromSourceDir :: (MonadThrow m) => Module -> Path Abs File -> m (Path Rel File)
getRelPathFromSourceDir someModule path = do
  let sourceDir = getSourceDir someModule
  case stripProperPrefix sourceDir path of
    Just relPath ->
      return relPath
    Nothing ->
      throwM $
        userError $
          "the source file `"
            <> toFilePath path
            <> "` is not located in the source directory `"
            <> toFilePath sourceDir
            <> "`"
