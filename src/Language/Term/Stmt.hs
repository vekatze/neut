module Language.Term.Stmt
  ( ConsInfo,
    TropeEntryF (..),
    TropeEntry,
    StmtF (..),
    Stmt,
    StrippedStmt,
    getStmtName,
    getStmtName',
    isMacroStmt,
  )
where

import Binary.Derive (deriveBinary)
import Control.Comonad.Cofree
import Data.Maybe
import Language.Common.Binder
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.Discriminant qualified as D
import Language.Common.ExternalName qualified as EN
import Language.Common.Foreign qualified as F
import Language.Common.IsActual (IsActual)
import Language.Common.IsConstLike
import Language.Common.IsDestPassing
import Language.Common.RuleKind (RuleKind)
import Language.Common.StmtKind (isDeferredStmtKind)
import Language.Common.StmtKind qualified as SK
import Language.Term.Term qualified as TM
import Logger.Hint

type ConsInfo = (DD.DefiniteDescription, [BinderF TM.Type], D.Discriminant)

data TropeEntryF t a = TropeEntry
  { tropeEntryLoc :: SavedHint,
    tropeEntryTargetName :: DD.DefiniteDescription,
    tropeEntryTargetArgs :: [t],
    tropeEntryExpParams :: [BinderF t],
    tropeEntryDefaultParams :: [BinderF t],
    tropeEntryIsDestPassing :: IsDestPassing,
    tropeEntryCodType :: t,
    tropeEntryBody :: a,
    tropeEntryHelperName :: DD.DefiniteDescription
  }

type TropeEntry = TropeEntryF TM.Type TM.Term

data StmtF t a
  = StmtDefine
      IsConstLike
      IsDestPassing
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
      IsActual
      DD.DefiniteDescription
      Int
      t -- unitType
      a -- discarder
      a -- copier
      a -- resourceSize
  | StmtTrope SavedHint DD.DefiniteDescription [TropeEntryF t a]
  | StmtVariadic RuleKind SavedHint DD.DefiniteDescription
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
    StmtDefine _ _ _ (SavedHint m) name _ _ _ _ _ ->
      return (m, name)
    StmtDefineType _ _ (SavedHint m) name _ _ _ _ _ ->
      return (m, name)
    StmtDefineResource (SavedHint m) _ name _ _ _ _ _ ->
      return (m, name)
    StmtTrope (SavedHint m) name _ ->
      return (m, name)
    StmtVariadic _ (SavedHint m) name ->
      return (m, name)
    StmtForeign _ ->
      Nothing
    StmtExpose _ ->
      Nothing
    StmtNamespace (SavedHint m) name ->
      return (m, name)

isMacroStmt :: Stmt -> Bool
isMacroStmt stmt =
  case stmt of
    StmtDefine _ _ stmtKind _ _ _ _ _ _ _ ->
      isDeferredStmtKind stmtKind
    StmtTrope {} ->
      False
    _ ->
      False

deriveBinary [''TropeEntryF, ''StmtF]
