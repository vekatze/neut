module Language.Common.DefaultArgs
  ( DefaultArgs (..),
  )
where

import Data.Text qualified as T

data DefaultArgs a
  = ByKey [(T.Text, a)]
  | Aligned [Maybe a]
  deriving (Eq, Show, Functor, Foldable, Traversable)
