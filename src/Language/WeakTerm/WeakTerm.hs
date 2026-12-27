module Language.WeakTerm.WeakTerm
  ( WeakTerm,
    WeakTermF (..),
    WeakType,
    WeakTypeF (..),
    WeakForeign,
    intType,
    getTypeHint,
    fromLetSeq,
    fromBaseLowType,
    traverseTypeIO,
    traverseTypeApp,
  )
where

import App.App (App)
import Control.Comonad.Cofree
import Language.Common.Annotation qualified as AN
import Language.Common.Attr.Data qualified as AttrD
import Language.Common.Attr.DataIntro qualified as AttrDI
import Language.Common.Attr.Lam qualified as AttrL
import Language.Common.Attr.VarGlobal qualified as AttrVG
import Language.Common.AttrSpec qualified as AS
import Language.Common.BaseLowType qualified as BLT
import Language.Common.BasePrimType qualified as BPT
import Language.Common.Binder
import Language.Common.CallConvSpec qualified as CCS
import Language.Common.CodeVariant qualified as CV
import Language.Common.DecisionTree qualified as DT
import Language.Common.DefaultArgs qualified as DefaultArgs
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.Foreign
import Language.Common.HoleID
import Language.Common.Ident
import Language.Common.ImpArgs qualified as ImpArgs
import Language.Common.LocalDefKind qualified as LDK
import Language.Common.Magic (WeakMagic (..))
import Language.Common.Noema qualified as N
import Language.Common.PiKind (PiKind)
import Language.Common.PrimType qualified as PT
import Language.Common.SlotSize
import Language.Common.VarKind qualified as VK
import Language.WeakTerm.WeakPrimValue qualified as WPV
import Logger.Hint
import Logger.LogLevel

type WeakType = Cofree WeakTypeF Hint

data WeakTypeF a
  = Tau
  | TyVar Ident
  | TyVarGlobal AttrVG.Attr DD.DefiniteDescription
  | TyApp a [a]
  | Pi PiKind AS.AttrSpec [BinderF a] [BinderF a] [BinderF a] a
  | Data AttrD.Attr DD.DefiniteDescription [a]
  | Box a
  | BoxNoema a
  | Embed a
  | Code AS.AttrSpec a
  | PrimType PT.PrimType
  | Void
  | Resource DD.DefiniteDescription Int
  | TypeHole HoleID [WeakType]
  deriving (Functor, Foldable, Traversable)

type WeakTerm = Cofree WeakTermF Hint

data WeakTermF a
  = Var Ident
  | VarGlobal AttrVG.Attr DD.DefiniteDescription
  | PiIntro (AttrL.AttrF AS.AttrSpec WeakType) [BinderF WeakType] [BinderF WeakType] [(BinderF WeakType, WeakTerm)] a
  | PiElim (CCS.CallConvSpec WeakType) a (ImpArgs.ImpArgs WeakType) [a] (DefaultArgs.DefaultArgs a)
  | PiElimExact a
  | DataIntro AttrDI.Attr DD.DefiniteDescription [WeakType] [WeakType] [a]
  | DataElim N.IsNoetic [(Ident, a, WeakType)] (DT.DecisionTree WeakType a)
  | BoxIntro [(BinderF WeakType, a)] a
  | BoxIntroLift (Maybe WeakType) a
  | EmbedIntro a
  | BoxElim [(BinderF WeakType, a)] (BinderF WeakType) a [(BinderF WeakType, a)] a
  | CodeIntro CV.CodeVariant AS.AttrSpec a
  | CodeElim a
  | TauIntro WeakType
  | TauElim (Hint, VK.VarKind, Ident) a a
  | Let (BinderF WeakType) a a
  | LetRec
      LDK.LocalDefKind
      (AttrL.AttrF AS.AttrSpec WeakType)
      (BinderF WeakType)
      [BinderF WeakType]
      [BinderF WeakType]
      [(BinderF WeakType, WeakTerm)]
      a
      a
  | LetType (Hint, Ident) WeakType a
  | Invoke [DD.DefiniteDescription] a
  | Prim (WPV.WeakPrimValue WeakType)
  | Magic (WeakMagic WeakType WeakType a)
  | Annotation LogLevel (AN.Annotation WeakType) a
  deriving (Functor, Foldable, Traversable)

intType :: Hint -> WeakType
intType m =
  m :< PrimType (PT.Int slotIntSize)

getTypeHint :: WeakType -> Hint
getTypeHint (m :< _) =
  m

fromLetSeq :: [(BinderF WeakType, WeakTerm)] -> WeakTerm -> WeakTerm
fromLetSeq xts cont =
  case xts of
    [] ->
      cont
    (mxt@(m, _, _, _), e) : rest ->
      m :< Let mxt e (fromLetSeq rest cont)

fromBaseLowType :: Hint -> BLT.BaseLowType -> WeakType
fromBaseLowType m lt =
  case lt of
    BLT.PrimNum pt ->
      case pt of
        BPT.Int s ->
          m :< PrimType (PT.Int (BPT.extractSize s))
        BPT.Float s ->
          m :< PrimType (PT.Float (BPT.extractSize s))
    BLT.Pointer ->
      m :< PrimType PT.Pointer

type WeakForeign =
  ForeignF WeakType

traverseTypeIO :: (a -> IO b) -> WeakTypeF a -> IO (WeakTypeF b)
traverseTypeIO =
  traverse

traverseTypeApp :: (a -> App b) -> WeakTypeF a -> App (WeakTypeF b)
traverseTypeApp =
  traverse
