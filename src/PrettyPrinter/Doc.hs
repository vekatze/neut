module PrettyPrinter.Doc
  ( Doc (Nil),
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
  | Text T.Text
  | Line
  | Comment C.Comment
  | BreakParent
  | Concat Doc Doc
  | Nest Int Doc
  deriving (Show)

indent :: Int
indent =
  2

line :: Doc
line =
  Line

text :: T.Text -> Doc
text =
  Text

comment :: C.Comment -> Doc
comment com =
  case com of
    C.LineBreak ->
      Nil
    _ ->
      Comment com

breakParent :: Doc
breakParent =
  BreakParent

join :: [Doc] -> Doc
join =
  foldr concatDoc Nil

concatDoc :: Doc -> Doc -> Doc
concatDoc doc1 doc2 =
  case (doc1, doc2) of
    (Nil, _) ->
      doc2
    (_, Nil) ->
      doc1
    _ ->
      Concat doc1 doc2

nest :: Int -> Doc -> Doc
nest i doc =
  case doc of
    Nil ->
      Nil
    _ ->
      Nest i doc

data Atom
  = TextAtom T.Text
  | LineAtom Int
  | CommentAtom Int C.Comment

flatten :: Int -> Doc -> [Atom] -> [Atom]
flatten i doc rest =
  case doc of
    Nil ->
      rest
    Text t ->
      TextAtom t : rest
    Line ->
      LineAtom i : rest
    Comment com ->
      CommentAtom i com : rest
    BreakParent ->
      rest
    Concat doc1 doc2 ->
      flatten i doc1 (flatten i doc2 rest)
    Nest j doc' ->
      flatten (i + j) doc' rest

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
splitLines doc =
  splitLines' (newDocLine 0) $ flatten 0 doc []

splitLines' :: DocLine -> [Atom] -> [DocLine]
splitLines' current atoms =
  case atoms of
    [] ->
      [current]
    TextAtom t : rest ->
      splitLines' (addCode t current) rest
    LineAtom i : rest ->
      current : splitLines' (newDocLine i) rest
    CommentAtom i com : rest ->
      splitLines' (addComment (i, com) current) rest

addCode :: T.Text -> DocLine -> DocLine
addCode t docLine =
  if T.null t
    then docLine
    else
      docLine
        { codeTexts = t : codeTexts docLine,
          commentsWithinCode = commentsWithinCode docLine ++ filter (not . isBlankLine) (commentsAfterCode docLine),
          commentsAfterCode = []
        }

isBlankLine :: PlacedComment -> Bool
isBlankLine (_, com) =
  com == C.BlankLine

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
    C.LineBreak ->
      rows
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
        Text _ ->
          isMulti rest
        Line ->
          True
        Comment _ ->
          isMulti rest
        BreakParent ->
          True
        Concat doc1 doc2 ->
          isMulti $ doc1 : doc2 : rest
        Nest _ doc' ->
          isMulti $ doc' : rest

intercalate :: Doc -> [Doc] -> Doc
intercalate sep docList =
  case docList of
    [] ->
      Nil
    [doc] ->
      doc
    doc : rest ->
      join [doc, sep, intercalate sep rest]
