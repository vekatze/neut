module Kernel.Parse.Pattern
  ( Pattern (..),
    PatternRow,
    PatternMatrix,
    ConsInfo (..),
    Specializer (..),
    new,
    getHeadConstructors,
    coversAllConstructors,
    swapColumn,
    getClauseBody,
    mapMaybeRowM,
    consRow,
    unconsRow,
    getRows,
    eraseBinders,
  )
where

import App.Error
import Data.Containers.ListUtils qualified as ListUtils
import Data.Maybe
import Data.Text qualified as T
import Data.Vector qualified as V
import Kernel.Parse.Vector qualified as Vector
import Language.Common.Arity qualified as Arity
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.Discriminant qualified as D
import Language.Common.GlobalName (ConsCount)
import Language.Common.Ident
import Language.Common.IsConstLike
import Language.Common.Literal qualified as L
import Language.Common.VarKind
import Logger.Hint

data Pattern
  = Var VarKind Ident
  | WildcardVar
  | Cons ConsInfo
  | Literal L.Literal
  deriving (Show)

data ConsInfo = ConsInfo
  { consDD :: DD.DefiniteDescription,
    isConstLike :: IsConstLike,
    consCount :: ConsCount,
    disc :: D.Discriminant,
    dataDD :: DD.DefiniteDescription,
    dataArity :: Arity.Arity,
    consImpParamNames :: [T.Text],
    consArity :: Arity.Arity,
    impBinders :: [Maybe (Hint, Ident)],
    args :: [(Hint, Pattern)]
  }
  deriving (Show)

data Specializer
  = ConsSpecializer ConsInfo
  | LiteralSpecializer L.Literal

type PatternRow a =
  (V.Vector (Hint, Pattern), a)

type PatternColumn =
  [(Hint, Pattern)]

newtype PatternMatrix a
  = MakePatternMatrix (V.Vector (PatternRow a))
  deriving (Show)

mapMaybeRowM :: (Monad m) => (PatternRow a -> m (Maybe (PatternRow b))) -> PatternMatrix a -> m (PatternMatrix b)
mapMaybeRowM f (MakePatternMatrix mat) = do
  mat' <- mapM f mat
  return $ MakePatternMatrix $ V.catMaybes mat'

consRow :: PatternRow a -> PatternMatrix a -> PatternMatrix a
consRow row (MakePatternMatrix mat) =
  MakePatternMatrix $ V.cons row mat

unconsRow :: PatternMatrix a -> Maybe (PatternRow a, PatternMatrix a)
unconsRow (MakePatternMatrix mat) = do
  (headRow, rest) <- V.uncons mat
  return (headRow, MakePatternMatrix rest)

getRows :: PatternMatrix a -> [PatternRow a]
getRows (MakePatternMatrix rows) =
  V.toList rows

eraseBinders :: Pattern -> Pattern
eraseBinders pat =
  case pat of
    Var {} ->
      WildcardVar
    WildcardVar ->
      WildcardVar
    Cons consInfo -> do
      let impBinders' = map (const Nothing) (impBinders consInfo)
      let args' = map (fmap eraseBinders) (args consInfo)
      Cons $ consInfo {impBinders = impBinders', args = args'}
    Literal _ ->
      pat

new :: [PatternRow a] -> PatternMatrix a
new rows =
  MakePatternMatrix $ V.fromList rows

getHeadConstructors ::
  PatternMatrix a ->
  [(Hint, Specializer)]
getHeadConstructors (MakePatternMatrix rows) = do
  getColumnConstructors $ mapMaybe getHeadConstructors' $ V.toList rows

coversAllConstructors :: [(Hint, Specializer)] -> Bool
coversAllConstructors headConstructors =
  case headConstructors of
    (_, ConsSpecializer consInfo) : _ ->
      length headConstructors == consCount consInfo
        && all (isConstructorOf (dataDD consInfo) . snd) headConstructors
    _ ->
      False

isConstructorOf :: DD.DefiniteDescription -> Specializer -> Bool
isConstructorOf dd specializer =
  case specializer of
    ConsSpecializer consInfo ->
      dataDD consInfo == dd
    LiteralSpecializer _ ->
      False

getHeadConstructors' :: PatternRow a -> Maybe (Hint, Pattern)
getHeadConstructors' (rows, _) =
  case V.uncons rows of
    Just (r, _) ->
      return r
    Nothing ->
      Nothing

data PseudoDD
  = LiteralDD L.Literal
  | ConsDD DD.DefiniteDescription
  deriving (Eq, Ord)

consInfoToDD :: (Hint, Specializer) -> PseudoDD
consInfoToDD (_, specializer) =
  case specializer of
    LiteralSpecializer i ->
      LiteralDD i
    ConsSpecializer consInfo ->
      ConsDD $ consDD consInfo

getColumnConstructors :: PatternColumn -> [(Hint, Specializer)]
getColumnConstructors col = do
  ListUtils.nubOrdOn consInfoToDD $ mapMaybe getColumnConstructor col

getColumnConstructor ::
  (Hint, Pattern) ->
  Maybe (Hint, Specializer)
getColumnConstructor (mPat, pat) =
  case pat of
    Literal l ->
      return (mPat, LiteralSpecializer l)
    Cons consInfo ->
      return (mPat, ConsSpecializer consInfo)
    _ ->
      Nothing

-- swap column i and 0.
swapColumn :: Hint -> Int -> PatternMatrix a -> Either Error (PatternMatrix a)
swapColumn m i (MakePatternMatrix rows) =
  MakePatternMatrix <$> mapM (swapColumn' m i) rows

swapColumn' :: Hint -> Int -> PatternRow a -> Either Error (PatternRow a)
swapColumn' m i (row, e) = do
  row' <- Vector.swap m i row
  return (row', e)

-- get leaf if the row doesn't contain any cons; otherwise return
-- the index of the column that contains a cons
getClauseBody :: PatternRow a -> Either (Hint, Int) ([Maybe (Hint, VarKind, Ident)], a)
getClauseBody patternRow =
  case patternRow of
    (patList, e) ->
      getClauseBody' 0 [] patList e

getClauseBody' ::
  Int ->
  [Maybe (Hint, VarKind, Ident)] ->
  V.Vector (Hint, Pattern) ->
  a ->
  Either (Hint, Int) ([Maybe (Hint, VarKind, Ident)], a)
getClauseBody' index varList patList e =
  case V.uncons patList of
    Nothing ->
      Right (reverse varList, e)
    Just ((m, Var k x), rest) ->
      getClauseBody' (index + 1) (Just (m, k, x) : varList) rest e
    Just ((_, WildcardVar), rest) ->
      getClauseBody' (index + 1) (Nothing : varList) rest e
    Just ((m, _), _) ->
      Left (m, index)
