module Kernel.Common.PlatformRule
  ( PlatformRule (..),
    defaultPlatformPattern,
    selectRule,
  )
where

import Data.List (find)
import Kernel.Common.PlatformPattern (PlatformPattern, sameHostAndTarget)
import Logger.Hint (Hint, internalHint)

data PlatformRule a = PlatformRule
  { rulePlatformPattern :: (Hint, PlatformPattern),
    ruleBody :: a
  }
  deriving (Show, Eq)

defaultPlatformPattern :: (Hint, PlatformPattern)
defaultPlatformPattern =
  (internalHint, sameHostAndTarget)

selectRule :: (PlatformPattern -> Bool) -> [PlatformRule a] -> Maybe (PlatformRule a)
selectRule predicate =
  find (predicate . snd . rulePlatformPattern)
