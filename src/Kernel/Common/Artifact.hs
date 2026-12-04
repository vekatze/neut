module Kernel.Common.Artifact
  ( ArtifactTime (..),
  )
where

import Data.Time

data ArtifactTime = ArtifactTime
  { definitionCacheTime :: Maybe UTCTime,
    llvmTime :: Maybe UTCTime,
    objectTime :: Maybe UTCTime
  }
  deriving (Show, Ord, Eq)
