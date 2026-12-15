module Language.WeakTerm.WeakStmt
  ( WeakStmt (..),
    WeakTropeEntry (..),
    WeakStmtKindTerm,
    WeakStmtKindType,
  )
where

import Data.Set qualified as S
import Language.Common.Binder
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.ExternalName qualified as EN
import Language.Common.Geist qualified as G
import Language.Common.IsConstLike
import Language.Common.IsDestinationPassing
import Language.Common.NominalTag
import Language.Common.RuleKind (RuleKind)
import Language.Common.StmtKind qualified as SK
import Language.Common.VarKind qualified as VK
import Language.WeakTerm.WeakTerm qualified as WT
import Logger.Hint

type WeakStmtKindTerm =
  SK.StmtKindTerm WT.WeakType

type WeakStmtKindType =
  SK.StmtKindTypeF (BinderF WT.WeakType)

data WeakStmt
  = WeakStmtDefineTerm
      IsConstLike
      IsDestinationPassing
      (S.Set VK.TypeAttr)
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
      (S.Set VK.TypeAttr)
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
  | WeakStmtNominal [(NominalTag, G.Geist WT.WeakType)]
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
