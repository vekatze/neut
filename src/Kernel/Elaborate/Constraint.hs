module Kernel.Elaborate.Constraint
  ( Constraint (..),
    HoleSet,
    SuspendedConstraint (..),
  )
where

import Data.Set qualified as S
import Language.Common.HoleID qualified as HID
import Language.WeakTerm.WeakTerm qualified as WT

data Constraint
  = Eq WT.WeakType WT.WeakType -- (expected-type, actual-type)

type HoleSet =
  S.Set HID.HoleID

newtype SuspendedConstraint
  = SuspendedConstraint (HoleSet, (Constraint, Constraint))
