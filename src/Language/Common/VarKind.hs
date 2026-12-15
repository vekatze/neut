module Language.Common.VarKind
  ( VarKind (..),
    CopyKind (..),
    TypeAttr (..),
    normal,
    markedCopy,
    unmarkedCopy,
    isMarkedCopy,
    canCopy,
    withSource,
    withoutCopy,
    withAttr,
    attrList,
    isPreservedByNoema,
    reifyAttr,
    reifyAttrs,
    reifyUnsafeAttr,
    declarableAttrs,
    fromDeclarableText,
  )
where

import Binary.Derive (deriveBinary)
import Data.List (find)
import Data.Set qualified as S
import Data.Text qualified as T

data TypeAttr
  = Sized
  | Actual
  | Sync
  deriving (Eq, Ord, Show, Enum, Bounded)

data CopyKind
  = NoCopy
  | MarkedCopy
  | UnmarkedCopy
  deriving (Eq, Ord, Show)

data VarKind = VarKind
  { copyKind :: CopyKind,
    isSource :: Bool,
    typeAttrs :: S.Set TypeAttr
  }
  deriving (Eq, Ord, Show)

normal :: VarKind
normal =
  VarKind {copyKind = NoCopy, isSource = False, typeAttrs = S.empty}

markedCopy :: VarKind
markedCopy =
  VarKind {copyKind = MarkedCopy, isSource = False, typeAttrs = S.empty}

unmarkedCopy :: VarKind
unmarkedCopy =
  VarKind {copyKind = UnmarkedCopy, isSource = False, typeAttrs = S.empty}

isMarkedCopy :: VarKind -> Bool
isMarkedCopy k =
  copyKind k == MarkedCopy

canCopy :: VarKind -> Bool
canCopy k =
  copyKind k /= NoCopy

withSource :: VarKind -> VarKind
withSource k =
  k {isSource = True}

withoutCopy :: VarKind -> VarKind
withoutCopy k =
  k {copyKind = NoCopy}

withAttr :: TypeAttr -> VarKind -> VarKind
withAttr attr k =
  k {typeAttrs = S.insert attr (typeAttrs k)}

attrList :: VarKind -> [TypeAttr]
attrList k =
  S.toAscList $ typeAttrs k

isPreservedByNoema :: TypeAttr -> Bool
isPreservedByNoema attr =
  case attr of
    Sized ->
      False
    Actual ->
      False
    Sync ->
      True

reifyAttr :: TypeAttr -> T.Text
reifyAttr attr =
  case attr of
    Sized ->
      "sized"
    Actual ->
      "actual"
    Sync ->
      "sync"

reifyAttrs :: S.Set TypeAttr -> [T.Text]
reifyAttrs attrs =
  map reifyAttr $ S.toAscList attrs

declarableAttrs :: [TypeAttr]
declarableAttrs =
  [Actual, Sync]

fromDeclarableText :: T.Text -> Maybe TypeAttr
fromDeclarableText text =
  find (\attr -> reifyAttr attr == text) declarableAttrs

reifyUnsafeAttr :: TypeAttr -> T.Text
reifyUnsafeAttr attr =
  "unsafe-" <> reifyAttr attr

deriveBinary [''TypeAttr, ''CopyKind, ''VarKind]
