module Language.Common.GlobalName
  ( GlobalName (..),
    ConsCount,
    getIsConstLike,
    isNullary,
    disableConstLikeFlag,
  )
where

import Data.Text qualified as T
import Language.Common.Arity
import Language.Common.CallSite (IsSourceArg)
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.Discriminant qualified as D
import Language.Common.IsConstLike
import Language.Common.IsDestinationPassing
import Language.Common.PrimOp
import Language.Common.PrimType qualified as PT
import Language.Common.RuleKind (RuleKind)

type ConsCount =
  Int

data GlobalName
  = TopLevelFuncTerm Arity IsConstLike IsDestinationPassing
  | TopLevelMetaTerm Arity
  | TopLevelFuncType Arity IsConstLike
  | PrimType PT.PrimType
  | PrimOp PrimOp
  | Data Arity [(DD.DefiniteDescription, GlobalName)] IsConstLike
  | DataIntro DD.DefiniteDescription Arity [T.Text] [IsSourceArg] ConsCount D.Discriminant IsConstLike
  | Rule RuleKind
  | Trope
  | Namespace

getIsConstLike :: GlobalName -> IsConstLike
getIsConstLike gn =
  case gn of
    TopLevelFuncTerm _ isConstLike _ ->
      isConstLike
    TopLevelFuncType _ isConstLike ->
      isConstLike
    Data _ _ isConstLike ->
      isConstLike
    DataIntro _ _ _ _ _ _ isConstLike ->
      isConstLike
    Trope ->
      False
    _ ->
      False

isNullary :: GlobalName -> Bool
isNullary gn =
  case gn of
    TopLevelFuncTerm arity _ _ ->
      arity == fromInt 0
    TopLevelMetaTerm arity ->
      arity == fromInt 0
    TopLevelFuncType arity _ ->
      arity == fromInt 0
    Data arity _ _ ->
      arity == fromInt 0
    DataIntro _ dataArity consImpParamNames consSourceFlags _ _ _ ->
      dataArity == fromInt 0 && null consImpParamNames && null consSourceFlags
    Rule {} ->
      False
    Trope ->
      False
    Namespace ->
      False
    PrimType _ ->
      True
    PrimOp _ ->
      False

disableConstLikeFlag :: GlobalName -> GlobalName
disableConstLikeFlag gn =
  case gn of
    TopLevelFuncTerm arity _ isDestinationPassing ->
      TopLevelFuncTerm arity False isDestinationPassing
    TopLevelFuncType arity _ ->
      TopLevelFuncType arity False
    Data arity consInfo _ ->
      Data arity consInfo False
    DataIntro dataDD dataArity consImpParamNames consSourceFlags consCount discriminant False ->
      DataIntro dataDD dataArity consImpParamNames consSourceFlags consCount discriminant False
    Trope ->
      Trope
    _ ->
      gn
