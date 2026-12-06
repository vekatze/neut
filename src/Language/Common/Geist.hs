module Language.Common.Geist (Geist (..)) where

import Language.Common.Binder
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.IsConstLike
import Language.Common.IsDestinationPassing
import Logger.Hint

data Geist t = Geist
  { hint :: Hint,
    name :: DD.DefiniteDescription,
    isConstLike :: IsConstLike,
    isDestinationPassing :: IsDestinationPassing,
    impParams :: [BinderF t],
    expParams :: [BinderF t],
    defaultParams :: [BinderF t],
    cod :: t
  }
