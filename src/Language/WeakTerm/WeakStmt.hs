module Language.WeakTerm.WeakStmt
  ( WeakStmt (..),
    WeakTropeEntry (..),
    WeakStmtKindTerm,
    WeakStmtKindType,
  )
where

import Language.Common.Binder
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.ExternalName qualified as EN
import Language.Common.Geist qualified as G
import Language.Common.IsActual (IsActual)
import Language.Common.IsConstLike
import Language.Common.IsDestinationPassing
import Language.Common.NominalTag
import Language.Common.RuleKind (RuleKind)
import Language.Common.StmtKind qualified as SK
import Language.WeakTerm.WeakTerm qualified as WT
import Logger.Hint

type WeakStmtKindTerm =
  SK.StmtKindTermF DD.DefiniteDescription (BinderF WT.WeakType) WT.WeakType

type WeakStmtKindType =
  SK.StmtKindTypeF (BinderF WT.WeakType)

data WeakStmt
  = WeakStmtDefineTerm
      IsConstLike
      IsDestinationPassing
      WeakStmtKindTerm
      Hint
      DD.DefiniteDescription
      [BinderF WT.WeakType]
      [BinderF WT.WeakType]
      [(BinderF WT.WeakType, WT.WeakTerm)]
      WT.WeakType
      WT.WeakTerm
  | WeakStmtDefineType
      IsConstLike
      WeakStmtKindType
      Hint
      DD.DefiniteDescription
      [BinderF WT.WeakType]
      [BinderF WT.WeakType]
      [(BinderF WT.WeakType, WT.WeakTerm)]
      WT.WeakType
      WT.WeakType
  | WeakStmtDefineResource
      Hint
      IsActual
      DD.DefiniteDescription
      Int
      WT.WeakType -- unitType
      WT.WeakTerm -- discarder
      WT.WeakTerm -- copier
      WT.WeakTerm -- resourceSize
  | WeakStmtTrope
      Hint
      DD.DefiniteDescription
      [WeakTropeEntry]
  | WeakStmtRule RuleKind Hint DD.DefiniteDescription
  | WeakStmtNominal Hint [(NominalTag, G.Geist WT.WeakType)]
  | WeakStmtForeign [WT.WeakForeign]
  | WeakStmtExpose [(Hint, DD.DefiniteDescription, EN.ExternalName)]
  | WeakStmtNamespace Hint DD.DefiniteDescription

data WeakTropeEntry = WeakTropeEntry
  { weakTropeEntryHint :: Hint,
    weakTropeEntryTargetName :: DD.DefiniteDescription,
    weakTropeEntryTargetArgs :: [WT.WeakType],
    weakTropeEntryExpParams :: [BinderF WT.WeakType],
    weakTropeEntryDefaultParams :: [BinderF WT.WeakType],
    weakTropeEntryIsDestinationPassing :: IsDestinationPassing,
    weakTropeEntryCodType :: WT.WeakType,
    weakTropeEntryBody :: WT.WeakTerm,
    weakTropeEntryHelperName :: DD.DefiniteDescription
  }
