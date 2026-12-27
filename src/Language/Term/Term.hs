module Language.Term.Term
  ( Term,
    TermF (..),
    Type,
    TypeF (..),
    TypeEnv,
    insTypeEnv,
    isValue,
    fromLetSeq,
    getTypeSize,
    traverseTermIO,
  )
where

import Binary.Derive (deriveBinary)
import Control.Comonad.Cofree
import Data.Binary
import Data.IntMap qualified as IntMap
import Data.Set qualified as S
import Language.Common.Attr.Data qualified as AttrD
import Language.Common.Attr.DataIntro qualified as AttrDI
import Language.Common.Attr.Lam qualified as AttrL
import Language.Common.Attr.VarGlobal qualified as AttrVG
import Language.Common.BaseLowType qualified as BLT
import Language.Common.Binder
import Language.Common.CallConv qualified as CC
import Language.Common.CodeVariant qualified as CV
import Language.Common.DecisionTree qualified as DT
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.Ident
import Language.Common.Ident.Reify
import Language.Common.LocalDefKind qualified as LDK
import Language.Common.LowMagic qualified as LM
import Language.Common.Magic
import Language.Common.Noema qualified as N
import Language.Common.PiKind (PiKind)
import Language.Common.PrimType qualified as PT
import Language.Common.VarKind qualified as VK
import Language.Term.PrimValue qualified as PV
import Language.Term.TraceID (TraceID)
import Logger.Hint

-- Type representation
type Type = Cofree TypeF Hint

type ID = Int

data TypeF a
  = Tau
  | TyVar Ident
  | TyVarGlobal AttrVG.Attr DD.DefiniteDescription
  | TyApp a [a]
  | Pi PiKind (S.Set VK.TypeAttr) [BinderF a] [BinderF a] [BinderF a] a
  | Data AttrD.Attr DD.DefiniteDescription [a]
  | Box a
  | BoxNoema a
  | Embed a
  | Code (S.Set VK.TypeAttr) a
  | PrimType PT.PrimType
  | Void
  | Resource DD.DefiniteDescription ID
  deriving (Functor, Foldable, Traversable)

-- Term representation
type Term = Cofree TermF Hint

data TermF a
  = Var Ident
  | VarGlobal AttrVG.Attr DD.DefiniteDescription
  | PiIntro (AttrL.Attr Type) [BinderF Type] [BinderF Type] [(BinderF Type, a)] a
  | PiElim TraceID (CC.CallConv Type) a [Type] [a] [Maybe a]
  | DataIntro AttrDI.Attr DD.DefiniteDescription [Type] [Type] [a]
  | DataElim TraceID N.IsNoetic [(Ident, a, Type)] (DT.DecisionTree Type a)
  | BoxIntro TraceID [(BinderF Type, a)] a
  | BoxIntroLift Type a
  | EmbedIntro a
  | BoxElim TraceID [(BinderF Type, a)] (BinderF Type) a [(BinderF Type, a)] a
  | CodeIntro CV.CodeVariant a
  | CodeElim TraceID a
  | TauIntro Type
  | TauElim TraceID (Hint, VK.VarKind, Ident) a a
  | Let (BinderF Type) a a
  | LetRec
      LDK.LocalDefKind
      (AttrL.Attr Type)
      (BinderF Type)
      [BinderF Type]
      [BinderF Type]
      [(BinderF Type, a)]
      a
      a
  | Invoke [DD.DefiniteDescription] a
  | Prim (PV.PrimValue Type)
  | Magic TraceID (Magic BLT.BaseLowType Type a)
  deriving (Functor, Foldable, Traversable)

type TypeEnv =
  IntMap.IntMap Type

insTypeEnv :: [BinderF Type] -> TypeEnv -> TypeEnv
insTypeEnv xts tenv =
  case xts of
    [] ->
      tenv
    (_, _, x, t) : rest ->
      insTypeEnv rest $ IntMap.insert (toInt x) t tenv

isValue :: Term -> Bool
isValue term =
  case term of
    _ :< Var {} ->
      True
    _ :< VarGlobal {} ->
      True
    _ :< PiIntro {} ->
      True
    _ :< DataIntro _ _ _ _ consArgs ->
      all isValue consArgs
    _ :< CodeIntro {} ->
      True
    _ :< TauIntro _ ->
      True
    _ :< BoxIntroLift _ e ->
      isValue e
    _ :< EmbedIntro _ ->
      True
    _ :< Prim {} ->
      True
    _ :< Magic _ (LowMagic (LM.OpaqueValue _)) ->
      True
    _ ->
      False

fromLetSeq :: [(BinderF Type, Term)] -> Term -> Term
fromLetSeq xts cont =
  case xts of
    [] ->
      cont
    (mxt@(m, _, _, _), e) : rest ->
      m :< Let mxt e (fromLetSeq rest cont)

deriveBinary [''TypeF, ''TermF]

instance Binary Type where
  put (m :< e) = put m >> put e
  get = (:<) <$> get <*> get

instance Binary (Cofree TypeF ()) where
  put (m :< e) = put m >> put e
  get = (:<) <$> get <*> get

instance Binary (Cofree TermF ()) where
  put (m :< e) = put m >> put e
  get = (:<) <$> get <*> get

getTypeSize :: Type -> Int
getTypeSize (_ :< t) =
  case t of
    TyApp t1 args ->
      1 + getTypeSize t1 + sum (map getTypeSize args)
    Pi _ _ impParams expParams defaultParams cod ->
      1 + sum (map (\(_, _, _, t1) -> getTypeSize t1) (impParams ++ expParams ++ defaultParams)) + getTypeSize cod
    Data _ _ args ->
      1 + sum (map getTypeSize args)
    Box t1 ->
      1 + getTypeSize t1
    BoxNoema t1 ->
      1 + getTypeSize t1
    Embed t1 ->
      1 + getTypeSize t1
    Code _ t1 ->
      1 + getTypeSize t1
    _ ->
      1

traverseTermIO :: (a -> IO b) -> TermF a -> IO (TermF b)
traverseTermIO =
  traverse
