module Language.Common.ModuleDigest
  ( ModuleDigest (..),
    reify,
    fromByteString,
    fromText,
  )
where

import Binary.Derive (deriveBinary)
import Data.ByteString qualified as B
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Hashable
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import GHC.Generics
import Language.Common.Digest

newtype ModuleDigest
  = ModuleDigest T.Text
  deriving (Show, Ord, Eq, Generic)

instance Hashable ModuleDigest

reify :: ModuleDigest -> T.Text
reify (ModuleDigest digest) =
  digest

fromByteString :: B.ByteString -> ModuleDigest
fromByteString fileByteString =
  ModuleDigest $ TE.decodeUtf8 $ hashAndEncode fileByteString

fromText :: T.Text -> Either T.Text ModuleDigest
fromText digest =
  if T.length digest == B.length (hashAndEncode B.empty) && T.all isDigestChar digest
    then Right $ ModuleDigest digest
    else Left $ "Invalid module digest: " <> digest

isDigestChar :: Char -> Bool
isDigestChar c =
  isAsciiUpper c || isAsciiLower c || isDigit c || c == '-' || c == '_'

deriveBinary [''ModuleDigest]
