module Kernel.Parse.NameEnv
  ( NameBindings,
    NameEnv,
    emptyNameEnv,
  )
where

import Data.HashMap.Strict qualified as Map
import Data.Text qualified as T
import Kernel.Parse.Layer
import Kernel.Parse.Stage
import Language.Common.Ident
import Logger.Hint

type NameBindings = [(T.Text, (Hint, Ident, Layer, Stage))]

type NameEnv = Map.HashMap T.Text (Hint, Ident, Layer, Stage)

emptyNameEnv :: NameEnv
emptyNameEnv = Map.empty
