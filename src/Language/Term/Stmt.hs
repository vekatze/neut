module Language.Term.Stmt
  ( ConsInfo,
    TropeEntryF (..),
    TropeEntry,
    StmtF (..),
    Stmt,
    StrippedStmt,
    getStmtName,
    isEmittedStmt,
  )
where

import Binary.Derive (deriveBinary)
import Control.Comonad.Cofree
import Data.Maybe
import Data.Set qualified as S
import Language.Common.Binder
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.Discriminant qualified as D
import Language.Common.ExternalName qualified as EN
import Language.Common.Foreign qualified as F
import Language.Common.IsConstLike
import Language.Common.IsDestinationPassing
import Language.Common.RuleKind (RuleKind)
import Language.Common.StmtKind (isEmittedStmtKind)
import Language.Common.StmtKind qualified as SK
import Language.Common.VarKind qualified as VK
import Language.Term.Term qualified as TM
import Logger.Hint

type ConsInfo = (DD.DefiniteDescription, [BinderF TM.Type], D.Discriminant)

data TropeEntryF t a = TropeEntry
  { tropeEntryHint :: SavedHint,
    tropeEntryTargetName :: DD.DefiniteDescription,
    tropeEntryTargetArgs :: [t],
    tropeEntryExpParams :: [BinderF t],
    tropeEntryDefaultParams :: [BinderF t],
    tropeEntryIsDestinationPassing :: IsDestinationPassing,
    tropeEntryCodType :: t,
    tropeEntryBody :: a,
    tropeEntryHelperName :: DD.DefiniteDescription
  }

type TropeEntry = TropeEntryF TM.Type TM.Term

data StmtF t a
  = StmtDefineTerm
      IsConstLike
      IsDestinationPassing
      (S.Set VK.TypeAttr)
      (SK.StmtKindTerm t)
      SavedHint
      DD.DefiniteDescription
      [BinderF t]
      [BinderF t]
      [(BinderF t, a)]
      t
      a
  | StmtDefineType
      IsConstLike
      (SK.StmtKindType t)
      SavedHint
      DD.DefiniteDescription
      [BinderF t]
      [BinderF t]
      [(BinderF t, a)]
      t
      t
  | StmtDefineResource
      SavedHint
      (S.Set VK.TypeAttr)
      DD.DefiniteDescription
      Int
      t -- unitType
      a -- discarder
      a -- copier
      a -- resourceSize
  | StmtTrope SavedHint DD.DefiniteDescription [TropeEntryF t a]
  | StmtRule RuleKind SavedHint DD.DefiniteDescription
  | StmtForeign [F.Foreign]
  | StmtExpose [(SavedHint, DD.DefiniteDescription, EN.ExternalName, F.FunctionSignature)]
  | StmtNamespace SavedHint DD.DefiniteDescription

type Stmt = StmtF TM.Type TM.Term

type StrippedStmt = StmtF (Cofree TM.TypeF ()) (Cofree TM.TermF ())

getStmtName :: [Stmt] -> [(Hint, DD.DefiniteDescription)]
getStmtName =
  mapMaybe getStmtName'

getStmtName' :: Stmt -> Maybe (Hint, DD.DefiniteDescription)
getStmtName' stmt =
  case stmt of
    StmtDefineTerm _ _ _ _ (SavedHint m) name _ _ _ _ _ ->
      return (m, name)
    StmtDefineType _ _ (SavedHint m) name _ _ _ _ _ ->
      return (m, name)
    StmtDefineResource (SavedHint m) _ name _ _ _ _ _ ->
      return (m, name)
    StmtTrope (SavedHint m) name _ ->
      return (m, name)
    StmtRule _ (SavedHint m) name ->
      return (m, name)
    StmtForeign _ ->
      Nothing
    StmtExpose _ ->
      Nothing
    StmtNamespace (SavedHint m) name ->
      return (m, name)

isEmittedStmt :: Stmt -> Bool
isEmittedStmt stmt =
  case stmt of
    StmtDefineTerm _ _ _ stmtKind _ _ _ _ _ _ _ ->
      isEmittedStmtKind stmtKind
    _ ->
      True

deriveBinary [''TropeEntryF, ''StmtF]
