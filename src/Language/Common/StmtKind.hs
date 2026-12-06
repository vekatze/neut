module Language.Common.StmtKind
  ( StmtKindTerm (..),
    StmtKindTypeF (..),
    StmtKindType,
    toOpacityTerm,
    toLowOpacityTerm,
    toLowOpacityType,
    isDeferredStmtKind,
    isEmittedStmtKind,
    isMetaStmtKind,
    toText,
    toNominalTag,
  )
where

import Binary.Derive (deriveBinary)
import Data.Text qualified as T
import Language.Common.Binder
import Language.Common.DataInfo qualified as DI
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.Key
import Language.Common.NominalTag qualified as NT
import Language.Common.Opacity qualified as O

data StmtKindTerm t
  = Define
  | Inline
  | Constant
  | Template
  | DefineMeta
  | Main t
  | DataIntro [Key]

data StmtKindTypeF binder
  = Alias
  | Data DD.DefiniteDescription [binder] [DI.StmtConsInfo binder]

type StmtKindType a =
  StmtKindTypeF (BinderF a)

toOpacityTerm :: StmtKindTerm t -> O.Opacity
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

toLowOpacityTerm :: StmtKindTerm t -> O.Opacity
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

toLowOpacityType :: StmtKindTypeF x -> O.Opacity
toLowOpacityType stmtKind =
  case stmtKind of
    Alias ->
      O.Transparent
    Data {} ->
      O.Opaque

isDeferredStmtKind :: StmtKindTerm t -> Bool
isDeferredStmtKind stmtKind =
  case stmtKind of
    Template ->
      True
    DefineMeta ->
      True
    _ ->
      False

isEmittedStmtKind :: StmtKindTerm t -> Bool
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

isMetaStmtKind :: StmtKindTerm t -> Bool
isMetaStmtKind stmtKind =
  case stmtKind of
    DefineMeta ->
      True
    _ ->
      False

toNominalTag :: StmtKindTerm t -> Maybe NT.NominalTag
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

toText :: StmtKindTerm t -> T.Text
toText =
  maybe "define" NT.toText . toNominalTag

deriveBinary [''StmtKindTerm, ''StmtKindTypeF]
