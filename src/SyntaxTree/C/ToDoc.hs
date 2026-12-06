module SyntaxTree.C.ToDoc
  ( toDoc,
    toHoistedDoc,
    toBreakingDoc,
  )
where

import PrettyPrinter.Doc qualified as D
import SyntaxTree.C

toDoc :: C -> D.Doc
toDoc =
  D.join . map D.comment

toHoistedDoc :: C -> D.Doc
toHoistedDoc =
  toDoc . map toLineComment

toBreakingDoc :: C -> D.Doc
toBreakingDoc commentList =
  if isBlank commentList
    then D.Nil
    else D.join [toDoc commentList, D.breakParent]
