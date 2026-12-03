module Language.LowComp.LowComp
  ( Value (..),
    Comp (..),
    Op (..),
    AllocID,
    FreeID,
    StackSlotID,
    StackAllocInfo (..),
    LowCode (..),
    LowCodeInfo,
    GlobalEnv,
    ExportInfo,
    internalTrailingArgCount,
    StaticData (..),
    StaticMember (..),
    StaticDataInfo,
    Def,
    DefContent (..),
    Label,
    nop,
    traverseOpValues,
    mapOpValues,
    foldOpValues,
    getPhiList,
    getReturnValue,
  )
where

import Data.ByteString.Builder
import Data.Functor.Const (Const (..))
import Data.Functor.Identity (Identity (..))
import Data.HashMap.Strict qualified as Map
import Data.Text qualified as T
import Data.Traversable (for)
import Language.Common.BaseLowType qualified as BLT
import Language.Common.CellLayout qualified as CL
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.ExternalName qualified as EN
import Language.Common.Ident
import Language.Common.Ident.Reify
import Language.Common.LowType
import Language.Common.PrimNumSize
import Language.Common.PrimOp
import Language.LowComp.DeclarationName qualified as DN

data Value
  = VarLocal Ident
  | VarGlobal DD.DefiniteDescription
  | VarExternal EN.ExternalName
  | VarTextName T.Text
  | Int Integer
  | Float FloatSize Double
  | Address Integer
  | Null

instance Show Value where
  show v =
    case v of
      VarLocal x ->
        T.unpack $ toText' x
      VarGlobal dd ->
        T.unpack $ DD.reify dd
      VarExternal x ->
        T.unpack $ EN.reify x
      VarTextName name ->
        T.unpack name
      Int i ->
        show i
      Float _ f ->
        show f
      Address a ->
        "inttoptr (i64 " <> show a <> " to ptr)"
      Null ->
        "null"

type Label =
  Ident

type MustTail =
  Bool

data Comp
  = Return Value -- UpIntro
  | ReturnVoid
  | Let Ident Op Comp -- UpElim
  -- `Perform` is `Let` that discards the result of Op. This `Perform` is required separately
  -- since LLVM doesn't allow us to write something like `%foo = store i32 3, i32* %ptr`.
  | Perform Op Comp
  | Switch Value LowType Comp [(Integer, Comp)] [(Ident, LowType)] Comp
  | TailCall MustTail LowType Value [(LowType, Value)]
  | Unreachable -- for empty case analysis
  | Phi [Value]
  deriving (Show)

type AllocID =
  Int

type FreeID =
  Int

type StackSlotID =
  Int

type IsPure =
  Bool

data StackAllocInfo = StackAllocInfo
  { stackSlotID :: StackSlotID,
    stackElemType :: LowType,
    stackIndexType :: LowType,
    stackSize :: Either Integer Value
  }
  deriving (Show)

data Op
  = Call IsPure LowType Value [(LowType, Value)]
  | MagicCall LowType Value [(LowType, Value)] -- non-tail call (external)
  | GetElementPtr
      (Value, LowType) -- (base pointer, the type of base pointer)
      [(Value, LowType)] -- [(index, the-type-of-index)]
  | Bitcast
      Value
      LowType -- cast from
      LowType -- cast to
  | IntToPointer Value LowType
  | PointerToInt Value LowType
  | Load Value LowType
  | Store LowType Value Value
  | StackAlloc StackAllocInfo
  | StackLifetimeStart StackSlotID
  | StackLifetimeEnd StackSlotID
  | Calloc Value Value
  | Alloc (Either Integer Value) AllocID
  | AllocOpaque Value
  | Realloc Value Value
  | Free Value (Maybe Int) FreeID
  | PrimOp PrimOp [Value]
  deriving (Show)

{-# INLINEABLE traverseOpValues #-}
traverseOpValues :: (Applicative f) => (Value -> f Value) -> Op -> f Op
traverseOpValues f op =
  case op of
    Call isPure codType value args -> do
      value' <- f value
      args' <- traverse (traverse f) args
      pure $ Call isPure codType value' args'
    MagicCall codType value args -> do
      value' <- f value
      args' <- traverse (traverse f) args
      pure $ MagicCall codType value' args'
    GetElementPtr (base, baseType) indices -> do
      base' <- f base
      indices' <- for indices $ \(index, indexType) -> do
        index' <- f index
        pure (index', indexType)
      pure $ GetElementPtr (base', baseType) indices'
    Bitcast value from to -> do
      value' <- f value
      pure $ Bitcast value' from to
    IntToPointer value lowType -> do
      value' <- f value
      pure $ IntToPointer value' lowType
    PointerToInt value lowType -> do
      value' <- f value
      pure $ PointerToInt value' lowType
    Load value lowType -> do
      value' <- f value
      pure $ Load value' lowType
    Store lowType value pointer -> do
      value' <- f value
      pointer' <- f pointer
      pure $ Store lowType value' pointer'
    StackAlloc stackAllocInfo -> do
      size' <- traverse f (stackSize stackAllocInfo)
      pure $ StackAlloc stackAllocInfo {stackSize = size'}
    StackLifetimeStart {} ->
      pure op
    StackLifetimeEnd {} ->
      pure op
    Calloc num size -> do
      num' <- f num
      size' <- f size
      pure $ Calloc num' size'
    Alloc size allocID -> do
      size' <- traverse f size
      pure $ Alloc size' allocID
    AllocOpaque size -> do
      size' <- f size
      pure $ AllocOpaque size'
    Realloc pointer size -> do
      pointer' <- f pointer
      size' <- f size
      pure $ Realloc pointer' size'
    Free pointer size freeID -> do
      pointer' <- f pointer
      pure $ Free pointer' size freeID
    PrimOp primOp values -> do
      values' <- traverse f values
      pure $ PrimOp primOp values'

{-# INLINEABLE mapOpValues #-}
mapOpValues :: (Value -> Value) -> Op -> Op
mapOpValues f =
  runIdentity . traverseOpValues (Identity . f)

{-# INLINEABLE foldOpValues #-}
foldOpValues :: (Monoid m) => (Value -> m) -> Op -> m
foldOpValues f =
  getConst . traverseOpValues (Const . f)

type Def =
  (DD.DefiniteDescription, DefContent)

data DefContent = DefContent
  { codType :: LowType,
    params :: [(Ident, LowType)],
    body :: Comp
  }

type LowCodeInfo =
  (DN.DeclEnv, GlobalEnv, [Def], [StaticTextInfo], [StaticDataInfo], [ExportInfo])

type GlobalEnv =
  Map.HashMap EN.ExternalName BLT.BaseLowType

type ExportInfo =
  (EN.ExternalName, DefContent)

internalTrailingArgCount :: Int
internalTrailingArgCount =
  2

data LowCode
  = LowCodeMain DefContent LowCodeInfo
  | LowCodeNormal LowCodeInfo

type StaticTextInfo = (T.Text, (Builder, Int))

data StaticData
  = StaticInt IntSize Integer
  | StaticFloat FloatSize Double
  | StaticSymbol T.Text
  | StaticGlobal DD.DefiniteDescription
  | StaticNull

data StaticMember
  = StaticValue CL.FieldWidth StaticData
  | StaticZeroBytes Int

type StaticDataInfo = (T.Text, [StaticMember])

nop :: Value -> Op
nop v =
  Bitcast v Pointer Pointer

getPhiList :: Comp -> Maybe [Value]
getPhiList comp =
  case comp of
    Phi vs ->
      return vs
    Return {} ->
      Nothing
    ReturnVoid ->
      Nothing
    Let _ _ cont ->
      getPhiList cont
    Perform _ cont ->
      getPhiList cont
    Switch _ _ defaultBranch caseList _ cont -> do
      let branchList = defaultBranch : map snd caseList
      if any reachesJoin branchList
        then getPhiList cont
        else Nothing
    TailCall {} ->
      Nothing
    Unreachable ->
      Nothing

reachesJoin :: Comp -> Bool
reachesJoin comp =
  case getPhiList comp of
    Just _ ->
      True
    Nothing ->
      False

getReturnValue :: Comp -> Maybe Value
getReturnValue comp =
  case comp of
    Return v ->
      return v
    ReturnVoid ->
      Nothing
    Let _ _ cont ->
      getReturnValue cont
    Perform _ cont ->
      getReturnValue cont
    Switch _ _ _ _ _ cont ->
      getReturnValue cont
    TailCall {} ->
      Nothing
    Unreachable ->
      Nothing
    Phi {} ->
      Nothing
