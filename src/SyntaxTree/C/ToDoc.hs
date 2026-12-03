module SyntaxTree.C.ToDoc
  ( decode,
    decodeHoisted,
    decodeBreaking,
  )
where

import PrettyPrinter.Doc qualified as D
import SyntaxTree.C

decode :: C -> D.Doc
decode =
  D.join . map D.comment

decodeHoisted :: C -> D.Doc
decodeHoisted =
  decode . map toLineComment

decodeBreaking :: C -> D.Doc
decodeBreaking commentList =
  if isBlank commentList
    then D.Nil
    else D.join [decode commentList, D.breakParent]
