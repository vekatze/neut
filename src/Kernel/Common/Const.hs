module Kernel.Common.Const (module Kernel.Common.Const) where

import Data.Text qualified as T
import Language.Common.Const (doubleColon)
import Path

sourceFileExtension :: String
sourceFileExtension =
  ".nt"

archiveFileExtension :: T.Text
archiveFileExtension =
  ".tar.zst"

ensFileExtension :: String
ensFileExtension =
  ".ens"

verSep :: T.Text
verSep =
  "."

envVarCoreModuleURL :: String
envVarCoreModuleURL =
  "NEUT_CORE_MODULE_URL"

envVarCoreModuleDigest :: String
envVarCoreModuleDigest =
  "NEUT_CORE_MODULE_DIGEST"

envVarHome :: String
envVarHome =
  "NEUT_HOME"

moduleFile :: Path Rel File
moduleFile =
  $(mkRelFile "module.ens")

sourceRelDir :: Path Rel Dir
sourceRelDir =
  $(mkRelDir "source")

cacheRelDir :: Path Rel Dir
cacheRelDir =
  $(mkRelDir "cache")

archiveRelDir :: Path Rel Dir
archiveRelDir =
  $(mkRelDir "archive")

artifactRelDir :: Path Rel Dir
artifactRelDir =
  $(mkRelDir "artifact")

entryRelDir :: Path Rel Dir
entryRelDir =
  $(mkRelDir "entry")

linkRelDir :: Path Rel Dir
linkRelDir =
  $(mkRelDir "link")

executableRelDir :: Path Rel Dir
executableRelDir =
  $(mkRelDir "executable")

foreignRelDir :: Path Rel Dir
foreignRelDir =
  $(mkRelDir "foreign")

foreignInputRelFile :: Path Rel File
foreignInputRelFile =
  $(mkRelFile "foreign-input")

allocatorRelDir :: Path Rel Dir
allocatorRelDir =
  $(mkRelDir "allocator")

ltoRelDir :: Path Rel Dir
ltoRelDir =
  $(mkRelDir "lto")

zenRelDir :: Path Rel Dir
zenRelDir =
  $(mkRelDir "zen")

buildRelDir :: Path Rel Dir
buildRelDir =
  $(mkRelDir "build")

dependencyRelDir :: Path Rel Dir
dependencyRelDir =
  $(mkRelDir "dependency")

aliasRelDir :: Path Rel Dir
aliasRelDir =
  $(mkRelDir "alias")

defaultReductionLimit :: Int
defaultReductionLimit =
  1000000

core :: T.Text
core =
  "core"

coreUnit :: T.Text
coreUnit =
  core <> doubleColon <> "unit" <> doubleColon <> "unit"

coreUnitUnit :: T.Text
coreUnitUnit =
  core <> doubleColon <> "unit" <> doubleColon <> "Unit"

coreBool :: T.Text
coreBool =
  core <> doubleColon <> "bool" <> doubleColon <> "bool"

coreBoolTrue :: T.Text
coreBoolTrue =
  core <> doubleColon <> "bool" <> doubleColon <> "True"

coreBoolFalse :: T.Text
coreBoolFalse =
  core <> doubleColon <> "bool" <> doubleColon <> "False"

coreEither :: T.Text
coreEither =
  core <> doubleColon <> "either" <> doubleColon <> "either"

coreEitherLeft :: T.Text
coreEitherLeft =
  core <> doubleColon <> "either" <> doubleColon <> "Left"

coreEitherRight :: T.Text
coreEitherRight =
  core <> doubleColon <> "either" <> doubleColon <> "Right"

coreString :: T.Text
coreString =
  core <> doubleColon <> "string" <> doubleColon <> "string"

coreCodeVariable :: T.Text
coreCodeVariable =
  core <> doubleColon <> "code" <> doubleColon <> "code-variable"

coreBinary :: T.Text
coreBinary =
  core <> doubleColon <> "binary" <> doubleColon <> "binary"

coreCSize :: T.Text
coreCSize =
  core <> doubleColon <> "c-size" <> doubleColon <> "c-size"

coreVector :: T.Text
coreVector =
  core <> doubleColon <> "vector"

coreDebugPanic :: T.Text
coreDebugPanic =
  core <> doubleColon <> "debug" <> doubleColon <> "panic"

coreTypeValueTypeValue :: T.Text
coreTypeValueTypeValue =
  core <> doubleColon <> "type-value" <> doubleColon <> "type-value"

holeLiteral :: T.Text
holeLiteral =
  "_"

unsafeArgcName :: T.Text
unsafeArgcName =
  "neut-unsafe-argc"

unsafeArgvName :: T.Text
unsafeArgvName =
  "neut-unsafe-argv"
