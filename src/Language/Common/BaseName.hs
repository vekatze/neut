module Language.Common.BaseName
  ( BaseName,
    reify,
    reflect,
    reflect',
    isCapitalized,
    form,
    lambdaName,
    muName,
    resource,
    mainName,
    zenName,
    fromText,
    base,
    core,
    this,
    imm,
    cls,
    reservedAlias,
    node,
    leaf,
    root,
    list,
    nil,
    consName,
    typeValue,
    fieldLayout,
    binary,
    vector,
    array,
    left,
    right,
    eitherType,
    unit,
    unitType,
    constructor,
    constructorType,
    field,
    fieldType,
    fieldTypeType,
    codeVariable,
    codeVariableType,
    known,
    unknown,
    direct,
    mixed,
    storageWidth,
    width8,
    width16,
    width32,
    width64,
    widthPointer,
    pair,
    pairType,
    stringType,
    boolType,
    trueConstructor,
    falseConstructor,
    fromTypeTag,
  )
where

import App.Error
import Binary.Derive (deriveBinary)
import Control.Monad
import Data.Char (isUpper)
import Data.Hashable
import Data.Set qualified as S
import Data.Text qualified as T
import GHC.Generics
import Language.Common.Const
import Language.Common.Ident (Ident)
import Language.Common.Ident.Reify (toText)
import Language.Common.TypeTag qualified as TT
import Logger.Hint qualified as H
import Prelude hiding (length)

newtype BaseName = MakeBaseName {reify :: T.Text}
  deriving (Generic, Show, Eq, Ord)

instance Hashable BaseName

reflect :: H.Hint -> T.Text -> Either Error BaseName
reflect m rawTxt = do
  when (T.any (`elem` ['#', ':']) rawTxt) $ do
    Left $ newError m $ "Invalid name: " <> rawTxt
  case map MakeBaseName $ T.split (nsSepChar ==) rawTxt of
    [baseName] ->
      return baseName
    _ ->
      Left $ newError m $ "No dots are allowed here: " <> rawTxt

reflect' :: T.Text -> Either Error BaseName
reflect' rawTxt = do
  when (T.any (`elem` ['#', ':']) rawTxt) $ do
    Left $ newError' $ "Invalid name: " <> rawTxt
  case map MakeBaseName $ T.split (nsSepChar ==) rawTxt of
    [baseName] ->
      return baseName
    _ ->
      Left $ newError' $ "No dots are allowed here: " <> rawTxt

isCapitalized :: BaseName -> Bool
isCapitalized (MakeBaseName bn) =
  case T.uncons bn of
    Nothing ->
      False
    Just (c, _) ->
      isUpper c

base :: BaseName
base =
  MakeBaseName "base"

core :: BaseName
core =
  MakeBaseName "core"

this :: BaseName
this =
  MakeBaseName "this"

mainName :: BaseName
mainName =
  MakeBaseName "main"

zenName :: BaseName
zenName =
  MakeBaseName "zen"

imm :: BaseName
imm =
  MakeBaseName "imm"

cls :: BaseName
cls =
  MakeBaseName "cls"

lambdaName :: Maybe T.Text -> Int -> BaseName
lambdaName mName i =
  case mName of
    Just name ->
      MakeBaseName $ name <> "." <> T.pack (show i)
    Nothing ->
      MakeBaseName $ "lam." <> T.pack (show i)

muName :: Ident -> Int -> BaseName
muName x i =
  MakeBaseName $ toText x <> "." <> T.pack (show i)

resource :: BaseName
resource =
  MakeBaseName "resource"

form :: BaseName
form =
  MakeBaseName "form"

node :: BaseName
node =
  MakeBaseName "node"

leaf :: BaseName
leaf =
  MakeBaseName "leaf"

root :: BaseName
root =
  MakeBaseName "root"

list :: BaseName
list =
  MakeBaseName "list"

nil :: BaseName
nil =
  MakeBaseName "Nil"

consName :: BaseName
consName =
  MakeBaseName "Cons"

typeValue :: BaseName
typeValue =
  MakeBaseName "type-value"

fieldLayout :: BaseName
fieldLayout =
  MakeBaseName "field-layout"

binary :: BaseName
binary =
  MakeBaseName "binary"

vector :: BaseName
vector =
  MakeBaseName "vector"

array :: BaseName
array =
  MakeBaseName "array"

left :: BaseName
left =
  MakeBaseName "Left"

right :: BaseName
right =
  MakeBaseName "Right"

unit :: BaseName
unit =
  MakeBaseName "Unit"

unitType :: BaseName
unitType =
  MakeBaseName "unit"

constructor :: BaseName
constructor =
  MakeBaseName "Constructor"

constructorType :: BaseName
constructorType =
  MakeBaseName "constructor"

field :: BaseName
field =
  MakeBaseName "Field"

fieldType :: BaseName
fieldType =
  MakeBaseName "field"

fieldTypeType :: BaseName
fieldTypeType =
  MakeBaseName "field-type"

codeVariable :: BaseName
codeVariable =
  MakeBaseName "Code-Variable"

codeVariableType :: BaseName
codeVariableType =
  MakeBaseName "code-variable"

known :: BaseName
known =
  MakeBaseName "Known"

unknown :: BaseName
unknown =
  MakeBaseName "Unknown"

direct :: BaseName
direct =
  MakeBaseName "Direct"

mixed :: BaseName
mixed =
  MakeBaseName "Mixed"

storageWidth :: BaseName
storageWidth =
  MakeBaseName "storage-width"

width8 :: BaseName
width8 =
  MakeBaseName "Width8"

width16 :: BaseName
width16 =
  MakeBaseName "Width16"

width32 :: BaseName
width32 =
  MakeBaseName "Width32"

width64 :: BaseName
width64 =
  MakeBaseName "Width64"

widthPointer :: BaseName
widthPointer =
  MakeBaseName "Width-Pointer"

pair :: BaseName
pair =
  MakeBaseName "Pair"

pairType :: BaseName
pairType =
  MakeBaseName "pair"

eitherType :: BaseName
eitherType =
  MakeBaseName "either"

stringType :: BaseName
stringType =
  MakeBaseName "string"

boolType :: BaseName
boolType =
  MakeBaseName "bool"

trueConstructor :: BaseName
trueConstructor =
  MakeBaseName "True"

falseConstructor :: BaseName
falseConstructor =
  MakeBaseName "False"

fromTypeTag :: TT.TypeTag -> BaseName
fromTypeTag tt =
  case tt of
    TT.Opaque ->
      MakeBaseName "Opaque"
    TT.Type ->
      MakeBaseName "Type"
    TT.Function ->
      MakeBaseName "Function"
    TT.Algebraic ->
      MakeBaseName "Algebraic"
    TT.Noema ->
      MakeBaseName "Noema"
    TT.Enum ->
      MakeBaseName "Enum"
    TT.Int1 ->
      MakeBaseName "Int1"
    TT.Int2 ->
      MakeBaseName "Int2"
    TT.Int4 ->
      MakeBaseName "Int4"
    TT.Int8 ->
      MakeBaseName "Int8"
    TT.Int16 ->
      MakeBaseName "Int16"
    TT.Int32 ->
      MakeBaseName "Int32"
    TT.Int64 ->
      MakeBaseName "Int64"
    TT.Float16 ->
      MakeBaseName "Float16"
    TT.Float32 ->
      MakeBaseName "Float32"
    TT.Float64 ->
      MakeBaseName "Float64"
    TT.Pointer ->
      MakeBaseName "Pointer"
    TT.Void ->
      MakeBaseName "Void"
    TT.Rune ->
      MakeBaseName "Rune"
    TT.Binary ->
      MakeBaseName "Binary"
    TT.Vector ->
      MakeBaseName "Vector"
    TT.Array ->
      MakeBaseName "Array"
    TT.Wrapper ->
      MakeBaseName "Wrapper"
    TT.BoxT ->
      MakeBaseName "Box-T"

{-# INLINE fromText #-}
fromText :: T.Text -> BaseName
fromText txt =
  case T.find (nsSepChar ==) txt of
    Nothing ->
      MakeBaseName txt
    Just _ ->
      error $
        "Rule.BaseName.fromText: given text `"
          <> T.unpack txt
          <> "` contains '.'"

reservedAlias :: S.Set BaseName
reservedAlias =
  S.fromList
    [ base,
      this
    ]

deriveBinary [''BaseName]
