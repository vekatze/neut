module Language.Common.Geist (Geist (..)) where

import Data.Set qualified as S
import Language.Common.Binder
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.IsConstLike
import Language.Common.IsDestinationPassing
import Language.Common.VarKind qualified as VK
import Logger.Hint

data Geist t = Geist
  { hint :: Hint,
    name :: DD.DefiniteDescription,
    isConstLike :: IsConstLike,
    isDestinationPassing :: IsDestinationPassing,
    typeAttrs :: S.Set VK.TypeAttr,
    impParams :: [BinderF t],
    expParams :: [BinderF t],
    defaultParams :: [BinderF t],
    cod :: t
  }
