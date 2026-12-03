module Language.Common.StmtKind
  ( BaseStmtKindTerm (..),
    BaseStmtKindType (..),
    StmtKindTerm,
    StmtKindType,
    toOpacityTerm,
    toLowOpacityTerm,
    toLowOpacityType,
    isDeferredStmtKind,
    isEmittedStmtKind,
    isMetaStmtKind,
    keyword,
    toNominalTag,
  )
where

import Binary.Derive (deriveBinary)
import Data.Text qualified as T
import Language.Common.Binder
import Language.Common.DataInfo qualified as DI
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.Discriminant qualified as D
import Language.Common.IsNominal (IsNominal)
import Language.Common.NominalTag qualified as NT
import Language.Common.Opacity qualified as O

data BaseStmtKindTerm name binder t
  = Define
  | Inline
  | Constant
  | Template
  | DefineMeta
  | Main t
  | DataIntro name [binder] [binder] [binder] D.Discriminant

data BaseStmtKindType binder
  = Alias
  | Data DD.DefiniteDescription [binder] [DI.StmtConsInfo binder] IsNominal

type StmtKindTerm a =
  BaseStmtKindTerm DD.DefiniteDescription (BinderF a) a

type StmtKindType a =
  BaseStmtKindType (BinderF a)

toOpacityTerm :: BaseStmtKindTerm name x t -> O.Opacity
toOpacityTerm stmtKind =
  case stmtKind of
    Define ->
      O.Opaque
    Inline ->
      O.Transparent
    Constant ->
      O.Transparent
    Template ->
      O.Transparent
    DefineMeta ->
      O.Transparent
    Main _ ->
      O.Opaque
    DataIntro {} ->
      O.Transparent

toLowOpacityTerm :: BaseStmtKindTerm name x t -> O.Opacity
toLowOpacityTerm stmtKind =
  case stmtKind of
    Define ->
      O.Opaque
    Inline ->
      O.Opaque
    Constant ->
      O.Opaque
    Template ->
      O.Opaque
    DefineMeta ->
      O.Opaque
    Main _ ->
      O.Opaque
    DataIntro {} ->
      O.Transparent

toLowOpacityType :: BaseStmtKindType x -> O.Opacity
toLowOpacityType stmtKind =
  case stmtKind of
    Alias ->
      O.Transparent
    Data {} ->
      O.Opaque

isDeferredStmtKind :: BaseStmtKindTerm name binder t -> Bool
isDeferredStmtKind stmtKind =
  case stmtKind of
    Template ->
      True
    DefineMeta ->
      True
    _ ->
      False

isEmittedStmtKind :: BaseStmtKindTerm name binder t -> Bool
isEmittedStmtKind stmtKind =
  case stmtKind of
    Define ->
      True
    Inline ->
      False
    Constant ->
      False
    Template ->
      False
    DefineMeta ->
      False
    Main _ ->
      True
    DataIntro {} ->
      True

isMetaStmtKind :: BaseStmtKindTerm name binder t -> Bool
isMetaStmtKind stmtKind =
  case stmtKind of
    DefineMeta ->
      True
    _ ->
      False

toNominalTag :: BaseStmtKindTerm name binder t -> Maybe NT.NominalTag
toNominalTag stmtKind =
  case stmtKind of
    Define ->
      Just NT.Define
    Inline ->
      Just NT.Inline
    Constant ->
      Just NT.Constant
    Template ->
      Just NT.Template
    DefineMeta ->
      Just NT.DefineMeta
    Main _ ->
      Just NT.Define
    DataIntro {} ->
      Nothing

keyword :: BaseStmtKindTerm name binder t -> T.Text
keyword =
  maybe "define" NT.nominalTagToText . toNominalTag

deriveBinary [''BaseStmtKindTerm, ''BaseStmtKindType]
