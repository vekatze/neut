module Language.Common.DecisionTree
  ( DecisionTree (..),
    CaseList,
    ConsCaseRecord (..),
    Case (..),
    getConstructors,
    isUnreachable,
    isLiteralCase,
    getCaseBody,
    getSwitchedCursors,
    findCase,
  )
where

import Binary.Derive (deriveBinary)
import Data.Maybe (catMaybes)
import Data.Set qualified as S
import Language.Common.Binder
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.Discriminant qualified as D
import Language.Common.Ident
import Language.Common.IsConstLike
import Language.Common.Literal qualified as L
import Logger.Hint

-- t: type parameter, a: term parameter
data DecisionTree t a
  = Leaf [Ident] a
  | Unreachable
  | Switch (Ident, t) (CaseList t a)
  | Select (BinderF t) (DecisionTree t a) (DecisionTree t a)
  deriving (Functor, Foldable, Traversable)

type CaseList t a = (DecisionTree t a, [Case t a])

data ConsCaseRecord t a = ConsCaseRecord
  { mCons :: Hint,
    consDD :: DD.DefiniteDescription,
    isConstLike :: IsConstLike,
    disc :: D.Discriminant,
    dataArgs :: [(t, t)],
    consImpBinders :: [BinderF t],
    consBinders :: [BinderF t],
    cont :: DecisionTree t a
  }
  deriving (Functor, Foldable, Traversable)

data Case t a
  = ConsCase (ConsCaseRecord t a)
  | LiteralCase Hint L.Literal (DecisionTree t a)
  deriving (Functor, Foldable, Traversable)

getConstructors :: [Case t a] -> [(DD.DefiniteDescription, IsConstLike)]
getConstructors clauseList = do
  catMaybes $ flip map clauseList $ \c -> do
    case c of
      ConsCase (ConsCaseRecord {..}) ->
        Just (consDD, isConstLike)
      LiteralCase {} ->
        Nothing

isUnreachable :: DecisionTree t a -> Bool
isUnreachable tree =
  case tree of
    Unreachable ->
      True
    _ ->
      False

isLiteralCase :: Case t a -> Bool
isLiteralCase decisionCase =
  case decisionCase of
    LiteralCase {} ->
      True
    ConsCase {} ->
      False

getCaseBody :: Case t a -> DecisionTree t a
getCaseBody decisionCase =
  case decisionCase of
    ConsCase (ConsCaseRecord {cont}) ->
      cont
    LiteralCase _ _ cont ->
      cont

getSwitchedCursors :: DecisionTree t a -> S.Set Ident
getSwitchedCursors tree =
  case tree of
    Leaf {} ->
      S.empty
    Unreachable ->
      S.empty
    Switch (cursor, _) (fallbackTree, caseList) ->
      S.insert cursor $ foldMap getSwitchedCursors $ fallbackTree : map getCaseBody caseList
    Select _ selector cont ->
      S.union (getSwitchedCursors selector) (getSwitchedCursors cont)

findCase :: D.Discriminant -> Case t a -> Maybe ([Ident], [(Ident, t)], DecisionTree t a)
findCase consDisc decisionCase =
  case decisionCase of
    LiteralCase {} ->
      Nothing
    ConsCase (ConsCaseRecord {..}) -> do
      if consDisc == disc
        then return (map getBinderIdent consImpBinders, map (\(_, _, x, t) -> (x, t)) consBinders, cont)
        else Nothing

deriveBinary [''ConsCaseRecord, ''DecisionTree, ''Case]
