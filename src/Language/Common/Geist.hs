module Language.Common.Geist (Geist (..)) where

import Language.Common.Binder
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.IsConstLike
import Language.Common.IsDestPassing
import Logger.Hint

data Geist t a = Geist
  { loc :: Hint,
    name :: DD.DefiniteDescription,
    isConstLike :: IsConstLike,
    isDestPassing :: IsDestPassing,
    impParams :: [BinderF t],
    expParams :: [BinderF t],
    defaultParams :: [(BinderF t, a)],
    cod :: t
  }
