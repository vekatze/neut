module Language.Common.Rune
  ( Rune,
    make,
    fromChar,
    asInt,
    asChar,
    toLiteralText,
  )
where

import Binary.Derive (deriveBinary)
import Codec.Binary.UTF8.String
import Data.Bits (shiftL, (.|.))
import Data.List qualified as List
import Data.Text qualified as T
import Language.Common.Text.Util (parseText, printRune)

newtype Rune
  = MkRune Char
  deriving (Eq, Ord, Show)

make :: T.Text -> Either T.Text Rune
make t = do
  case parseText t of
    Left reason ->
      Left $ "Could not interpret the following as a rune: " <> t <> "\nReason: " <> reason
    Right str' ->
      case T.uncons str' of
        Just (c, "") -> do
          return $ MkRune c
        _ -> do
          Left "The content of a rune literal must be of length 1"

asInt :: Rune -> Integer
asInt (MkRune r) = do
  let r' = encodeChar r
  List.foldl' (\acc byte -> (acc `shiftL` 8) .|. fromIntegral byte) 0 r'

asChar :: Rune -> Char
asChar (MkRune r) =
  r

fromChar :: Char -> Rune
fromChar =
  MkRune

toLiteralText :: Rune -> T.Text
toLiteralText (MkRune r) =
  "`" <> printRune r <> "`"

deriveBinary [''Rune]
