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
  = OpenRow T.Text
  | ClosedRow T.Text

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
    OpenRow t ->
      t
    ClosedRow t ->
      t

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
      ClosedRow "" : rows
    ([], comments) ->
      placeTrailing rows comments
    _ -> do
      let aboveIndent = if startsWithCloser code then lineIndent + indent else lineIndent
      let align = map (\(_, com) -> (aboveIndent, com))
      let rows' = placeBelow (placeTrailing rows (align commentsBeforeCode)) (align commentsWithinCode)
      placeTrailing (OpenRow (T.replicate lineIndent " " <> code) : rows') commentsAfterCode

placeTrailing :: ReversedRows -> [PlacedComment] -> ReversedRows
placeTrailing rows comments =
  case (rows, comments) of
    (OpenRow code : restRows, (_, com) : restComments)
      | C.commentType com == C.InlineComment ->
          placeBelow (ClosedRow (T.stripEnd code <> " " <> showComment com) : restRows) restComments
    _ ->
      placeBelow rows comments

placeBelow :: ReversedRows -> [PlacedComment] -> ReversedRows
placeBelow =
  List.foldl' (\rows (i, com) -> ClosedRow (T.replicate i " " <> showComment com) : rows)

showComment :: C.Comment -> T.Text
showComment com =
  "//" <> C.commentText com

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
