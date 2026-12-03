module Kernel.Common.Platform
  ( Platform (..),
    PlatformPair (..),
    reifyName,
    reflectName,
    reifyPair,
    allPairs,
    isBuildable,
    detectHost,
    getArch,
    getOS,
  )
where

import Data.List (find)
import Data.Text qualified as T
import Kernel.Common.Arch qualified as Arch
import Kernel.Common.OS qualified as OS
import System.Info qualified as SI

data Platform
  = Arm64Darwin
  | Amd64Linux
  | Arm64Linux
  | Wasm32Wasip1
  | Wasm32Wasip1Web
  deriving (Eq, Enum, Bounded)

data PlatformPair = PlatformPair
  { host :: Platform,
    target :: Platform
  }

reifyPair :: PlatformPair -> T.Text
reifyPair pair =
  reifyName (host pair) <> "/" <> reifyName (target pair)

allPairs :: [PlatformPair]
allPairs =
  [PlatformPair {host, target} | host <- [minBound .. maxBound], target <- [minBound .. maxBound]]

reifyName :: Platform -> T.Text
reifyName platform =
  case platform of
    Arm64Darwin ->
      "arm64-darwin"
    Amd64Linux ->
      "amd64-linux"
    Arm64Linux ->
      "arm64-linux"
    Wasm32Wasip1 ->
      "wasm32-wasip1"
    Wasm32Wasip1Web ->
      "wasm32-wasip1-web"

reflectName :: T.Text -> Maybe Platform
reflectName text =
  find (\platform -> reifyName platform == text) [minBound .. maxBound]

getArch :: Platform -> Arch.Arch
getArch platform =
  case platform of
    Arm64Darwin ->
      Arch.Arm64
    Amd64Linux ->
      Arch.Amd64
    Arm64Linux ->
      Arch.Arm64
    Wasm32Wasip1 ->
      Arch.Wasm32
    Wasm32Wasip1Web ->
      Arch.Wasm32

getOS :: Platform -> OS.OS
getOS platform =
  case platform of
    Arm64Darwin ->
      OS.Darwin
    Amd64Linux ->
      OS.Linux
    Arm64Linux ->
      OS.Linux
    Wasm32Wasip1 ->
      OS.Wasip1
    Wasm32Wasip1Web ->
      OS.Wasip1

isNative :: Platform -> Bool
isNative platform =
  getOS platform /= OS.Wasip1

isBuildable :: PlatformPair -> Bool
isBuildable pair =
  isNative (host pair) && (target pair == host pair || not (isNative (target pair)))

detectHost :: Either T.Text Platform
detectHost = do
  hostArch <-
    case SI.arch of
      "amd64" ->
        Right Arch.Amd64
      "x86_64" ->
        Right Arch.Amd64
      "arm64" ->
        Right Arch.Arm64
      "aarch64" ->
        Right Arch.Arm64
      unknownArch ->
        Left $ "Unknown architecture: " <> T.pack unknownArch
  hostOS <-
    case SI.os of
      "linux" ->
        Right OS.Linux
      "darwin" ->
        Right OS.Darwin
      unknownOS ->
        Left $ "Unknown OS: " <> T.pack unknownOS
  case find (\platform -> getArch platform == hostArch && getOS platform == hostOS) [minBound .. maxBound] of
    Just platform ->
      Right platform
    Nothing ->
      Left $ "Unsupported platform: " <> Arch.reify hostArch <> "-" <> OS.reify hostOS
