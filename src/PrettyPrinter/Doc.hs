module PrettyPrinter.Doc
  ( Doc (..),
    indent,
    line,
    text,
    comment,
    breakParent,
    join,
    nest,
    layout,
    isMulti,
    intercalate,
  )
where

import Data.List qualified as List
import Data.Text qualified as T
import SyntaxTree.C qualified as C

data Doc
  = Nil
  | Text T.Text Doc
  | Line Int Doc
  | Comment Int C.Comment Doc
  | BreakParent Doc
  deriving (Show)

indent :: Int
indent =
  2

line :: Doc
line = Line 0 Nil

text :: T.Text -> Doc
text t = Text t Nil

comment :: C.Comment -> Doc
comment com = Comment 0 com Nil

breakParent :: Doc
breakParent = BreakParent Nil

join :: [Doc] -> Doc
join =
  foldr _join Nil

_join :: Doc -> Doc -> Doc
_join doc1 doc2 =
  case doc1 of
    Nil ->
      doc2
    Text t x ->
      Text t (_join x doc2)
    Line i x ->
      Line i (_join x doc2)
    Comment i com x ->
      Comment i com (_join x doc2)
    BreakParent x ->
      BreakParent (_join x doc2)

nest :: Int -> Doc -> Doc
nest i doc =
  case doc of
    Nil ->
      Nil
    Text t x ->
      Text t (nest i x)
    Line j x ->
      Line (i + j) (nest i x)
    Comment j com x ->
      Comment (i + j) com (nest i x)
    BreakParent x ->
      BreakParent (nest i x)

type PlacedComment =
  (Int, C.Comment)

data DocLine = DocLine
  { lineIndent :: Int,
    commentsBeforeCode :: [PlacedComment],
    codeTexts :: [T.Text],
    commentsWithinCode :: [PlacedComment],
    commentsAfterCode :: [PlacedComment]
  }

data Row
  = CodeRow T.Text (Maybe T.Text)
  | CommentRow T.Text
  | BlankRow

type ReversedRows =
  [Row]

layout :: Doc -> T.Text
layout doc = do
  let docLines = splitLines doc
  let rows = List.foldl' placeLine [] docLines
  let body = map getRowText $ reverse rows
  case reverse docLines of
    lastLine : _
      | not (null (codeTexts lastLine)),
        null (commentsAfterCode lastLine) ->
          T.intercalate "\n" body
    _ ->
      T.concat $ map (<> "\n") $ dropLastBlankRow body

dropLastBlankRow :: [T.Text] -> [T.Text]
dropLastBlankRow body =
  case reverse body of
    "" : rest ->
      reverse rest
    _ ->
      body

getRowText :: Row -> T.Text
getRowText row =
  case row of
    CodeRow code Nothing ->
      code
    CodeRow code (Just body) ->
      T.stripEnd code <> " " <> showComment body
    CommentRow t ->
      t
    BlankRow ->
      ""

newDocLine :: Int -> DocLine
newDocLine lineIndent =
  DocLine
    { lineIndent,
      commentsBeforeCode = [],
      codeTexts = [],
      commentsWithinCode = [],
      commentsAfterCode = []
    }

splitLines :: Doc -> [DocLine]
splitLines =
  splitLines' $ newDocLine 0

splitLines' :: DocLine -> Doc -> [DocLine]
splitLines' current doc =
  case doc of
    Nil ->
      [current]
    Text t x ->
      splitLines' (addCode t current) x
    Line i x ->
      current : splitLines' (newDocLine i) x
    Comment i com x ->
      splitLines' (addComment (i, com) current) x
    BreakParent x ->
      splitLines' current x

addCode :: T.Text -> DocLine -> DocLine
addCode t docLine =
  if T.null t
    then docLine
    else
      docLine
        { codeTexts = t : codeTexts docLine,
          commentsWithinCode = commentsWithinCode docLine ++ commentsAfterCode docLine,
          commentsAfterCode = []
        }

addComment :: PlacedComment -> DocLine -> DocLine
addComment placed docLine =
  if null (codeTexts docLine)
    then docLine {commentsBeforeCode = commentsBeforeCode docLine ++ [placed]}
    else docLine {commentsAfterCode = commentsAfterCode docLine ++ [placed]}

placeLine :: ReversedRows -> DocLine -> ReversedRows
placeLine rows DocLine {lineIndent, commentsBeforeCode, codeTexts, commentsWithinCode, commentsAfterCode} = do
  let code = T.concat $ reverse codeTexts
  case (codeTexts, commentsBeforeCode) of
    ([], []) ->
      placeBlankRow rows
    ([], comments) ->
      placeTrailing rows comments
    _ -> do
      let aboveIndent = if startsWithCloser code then lineIndent + indent else lineIndent
      let align = map (\(_, com) -> (aboveIndent, com))
      let rows' = placeBelow (placeTrailing rows (align commentsBeforeCode)) (align commentsWithinCode)
      let rows'' = if startsWithClosingBracket code then dropBlankRow rows' else rows'
      placeTrailing (CodeRow (T.replicate lineIndent " " <> code) Nothing : rows'') commentsAfterCode

placeTrailing :: ReversedRows -> [PlacedComment] -> ReversedRows
placeTrailing rows comments =
  case (rows, comments) of
    (CodeRow code Nothing : restRows, (_, C.InlineComment body) : rest) ->
      placeBelow (CodeRow code (Just body) : restRows) rest
    _ ->
      placeBelow rows comments

placeBelow :: ReversedRows -> [PlacedComment] -> ReversedRows
placeBelow =
  List.foldl' placeCommentRow

placeCommentRow :: ReversedRows -> PlacedComment -> ReversedRows
placeCommentRow rows (i, com) =
  case com of
    C.InlineComment body ->
      CommentRow (T.replicate i " " <> showComment body) : rows
    C.LineComment body ->
      CommentRow (T.replicate i " " <> showComment body) : rows
    C.BlankLine ->
      placeBlankRow rows

placeBlankRow :: ReversedRows -> ReversedRows
placeBlankRow rows =
  case rows of
    [] ->
      []
    BlankRow : _ ->
      rows
    CodeRow code _ : _
      | endsWithOpeningBracket code ->
          rows
    _ ->
      BlankRow : rows

dropBlankRow :: ReversedRows -> ReversedRows
dropBlankRow rows =
  case rows of
    BlankRow : rest ->
      rest
    _ ->
      rows

showComment :: T.Text -> T.Text
showComment body =
  "//" <> body

endsWithOpeningBracket :: T.Text -> Bool
endsWithOpeningBracket code =
  case T.unsnoc (T.stripEnd code) of
    Just (_, lastChar) ->
      lastChar `elem` ("([{" :: String)
    Nothing ->
      False

startsWithClosingBracket :: T.Text -> Bool
startsWithClosingBracket code =
  case T.uncons code of
    Just (headChar, _) ->
      headChar `elem` (")]}" :: String)
    Nothing ->
      False

startsWithCloser :: T.Text -> Bool
startsWithCloser code =
  case T.uncons code of
    Just (headChar, _) ->
      headChar `elem` (")]}>|=" :: String)
    Nothing ->
      False

isMulti :: [Doc] -> Bool
isMulti docList =
  case docList of
    [] ->
      False
    doc : rest ->
      case doc of
        Nil ->
          isMulti rest
        Text _ next ->
          isMulti $ next : rest
        Line {} ->
          True
        Comment _ _ next ->
          isMulti $ next : rest
        BreakParent {} ->
          True

intercalate :: Doc -> [Doc] -> Doc
intercalate sep docList =
  case docList of
    [] ->
      Nil
    [doc] ->
      doc
    doc : rest ->
      join [doc, sep, intercalate sep rest]
