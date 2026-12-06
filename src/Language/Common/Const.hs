module Language.Common.Const (module Language.Common.Const) where

import Data.Text qualified as T

nsSepChar :: Char
nsSepChar =
  '.'

nsSep :: T.Text
nsSep =
  T.singleton nsSepChar

doubleColon :: T.Text
doubleColon =
  "::"

anonymousVarPrefix :: T.Text
anonymousVarPrefix =
  "{}"

isAnonymousName :: T.Text -> Bool
isAnonymousName =
  T.isPrefixOf anonymousVarPrefix

expVarPrefix :: T.Text
expVarPrefix =
  "!"
