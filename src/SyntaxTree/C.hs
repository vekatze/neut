module SyntaxTree.C
  ( C,
    Comment (..),
    toLineComment,
    isInlineComment,
    isBlank,
    joinComments,
  )
where

import Data.Text qualified as T

data Comment
  = InlineComment T.Text
  | LineComment T.Text
  | BlankLine
  deriving (Eq, Show, Ord)

-- list of comments
type C = [Comment]

toLineComment :: Comment -> Comment
toLineComment c =
  case c of
    InlineComment text ->
      LineComment text
    _ ->
      c

isInlineComment :: Comment -> Bool
isInlineComment c =
  case c of
    InlineComment _ ->
      True
    _ ->
      False

isBlank :: C -> Bool
isBlank =
  all (== BlankLine)

joinComments :: C -> C -> C
joinComments c1 c2 =
  case c1 of
    [] ->
      c2
    _ ->
      c1 ++ map toLineComment c2
