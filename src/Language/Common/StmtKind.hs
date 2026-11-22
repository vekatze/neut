module Language.Common.StmtKind
  ( BaseStmtKindTerm (..),
    BaseStmtKindType (..),
    StmtKindTerm,
    StmtKindType,
    toOpacityTerm,
    toLowOpacityTerm,
    toLowOpacityType,
    isDeferredStmtKind,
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
  | MacroInline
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
      O.Clear
    Constant ->
      O.Clear
    Template ->
      O.Clear
    MacroInline ->
      O.Clear
    Main _ ->
      O.Opaque
    DataIntro {} ->
      O.Clear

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
    MacroInline ->
      O.Opaque
    Main _ ->
      O.Opaque
    DataIntro {} ->
      O.Clear

toLowOpacityType :: BaseStmtKindType x -> O.Opacity
toLowOpacityType stmtKind =
  case stmtKind of
    Alias ->
      O.Clear
    Data {} ->
      O.Opaque

isDeferredStmtKind :: BaseStmtKindTerm name binder t -> Bool
isDeferredStmtKind stmtKind =
  case stmtKind of
    Template ->
      True
    MacroInline ->
      True
    _ ->
      False

isMetaStmtKind :: BaseStmtKindTerm name binder t -> Bool
isMetaStmtKind stmtKind =
  case stmtKind of
    Template ->
      True
    MacroInline ->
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
    MacroInline ->
      Just NT.MacroInline
    Main _ ->
      Just NT.Define
    DataIntro {} ->
      Nothing

keyword :: BaseStmtKindTerm name binder t -> T.Text
keyword =
  maybe "define" NT.nominalTagToText . toNominalTag

deriveBinary [''BaseStmtKindTerm, ''BaseStmtKindType]
