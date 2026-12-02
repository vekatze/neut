module SyntaxTree.C
  ( C,
    Comment (..),
    toLineComment,
    isInlineComment,
    isBlank,
    isSpacing,
    joinComments,
  )
where

import Data.Text qualified as T

data Comment
  = InlineComment T.Text
  | LineComment T.Text
  | LineBreak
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

isSpacing :: Comment -> Bool
isSpacing c =
  case c of
    LineBreak ->
      True
    BlankLine ->
      True
    _ ->
      False

isBlank :: C -> Bool
isBlank =
  all isSpacing

joinComments :: C -> C -> C
joinComments c1 c2 =
  if all (== LineBreak) c1
    then c1 ++ c2
    else c1 ++ map toLineComment c2
