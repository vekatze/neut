module SyntaxTree.Series.ToDoc
  ( ClauseDoc,
    toDoc,
    toClausesDoc,
    toHeadDoc,
  )
where

import Data.Text qualified as T
import PrettyPrinter.Doc qualified as D
import PrettyPrinter.Piece qualified as PI
import SyntaxTree.C
import SyntaxTree.C.ToDoc qualified as C
import SyntaxTree.Series

type ClauseDoc =
  (D.Doc, T.Text, D.Doc)

toDoc :: Series D.Doc -> D.Doc
toDoc series =
  if isPartOfHead series
    then toHeadDoc series
    else _toDoc False series

toHeadDoc :: Series D.Doc -> D.Doc
toHeadDoc =
  withoutBreakingByComments (_toDoc False)

isPartOfHead :: Series a -> Bool
isPartOfHead series =
  case container series of
    Nothing ->
      True
    Just Angle ->
      True
    Just Brace ->
      False
    Just _ ->
      null (elems series)

withoutBreakingByComments :: (Series D.Doc -> D.Doc) -> Series D.Doc -> D.Doc
withoutBreakingByComments docFromSeries series =
  if hasOptionalSeparator series
    then docFromSeries series
    else D.join [C.toHoistedDoc (comments series), docFromSeries (removeComments series)]

_toDoc :: Bool -> Series D.Doc -> D.Doc
_toDoc forceVertical series = do
  let prefix' = docFromPrefix series
  let sep = separator series
  case (container series, isEmpty series) of
    (Nothing, True) ->
      D.Nil
    (Nothing, _) -> do
      let isVertical = forceVertical || hasOptionalSeparator series
      let arranger = if isVertical then PI.arrangeVertical else PI.arrange
      let intercalate =
            case sep of
              Bar -> barSeq
              Comma -> commaSeq
      PI.arrange
        [ PI.inject prefix',
          PI.inject $ arranger $ intercalate (elems series) isVertical (trailingComment series)
        ]
    (Just k, _) -> do
      let (open, close) = getContainerPair k
      let isVertical = forceVertical || hasOptionalSeparator series || hasComment series
      let arranger = if isVertical then PI.arrangeVertical else PI.arrange
      case sep of
        Bar -> do
          let layout = if isVertical then PI.block else PI.idOrNest
          PI.arrange
            [ PI.inject prefix',
              PI.inject $ D.text open,
              layout $ arranger $ barSeq (elems series) isVertical (trailingComment series),
              PI.inject $ D.text close
            ]
        Comma
          | isVertical ->
              PI.arrange
                [ PI.inject prefix',
                  PI.inject $ D.text open,
                  PI.nest $ arranger $ commaSeq (elems series) isVertical (trailingComment series),
                  PI.inject $ D.text close
                ]
          | otherwise ->
              D.join [prefix', D.text open, PI.arrange $ commaSeqHorizontal $ extract series, D.text close]

isVerticalSeries :: Series ClauseDoc -> Bool
isVerticalSeries series = do
  let b1 = hasOptionalSeparator series
  let b2 = hasComment series
  let (domList, _, codList) = unzip3 $ extract series
  let b3 = D.isMulti $ domList ++ codList
  b1 || b2 || b3

toClausesDoc :: Series ClauseDoc -> D.Doc
toClausesDoc series = do
  if isVerticalSeries series
    then _toDoc True $ fmap docFromVerticalClause series
    else _toDoc False $ fmap docFromHorizontalClause series

docFromVerticalClause :: ClauseDoc -> D.Doc
docFromVerticalClause (dom, delim, cod) = do
  let domLayout = if D.isMulti [dom] then PI.inject else PI.horizontal
  PI.arrange
    [ domLayout dom,
      PI.inject $ D.text delim,
      PI.inject D.line,
      PI.inject cod
    ]

docFromHorizontalClause :: ClauseDoc -> D.Doc
docFromHorizontalClause (dom, delim, cod) = do
  PI.arrange
    [ PI.horizontal dom,
      PI.horizontal $ D.text delim,
      PI.inject cod
    ]

commaSeq :: [(C, D.Doc)] -> Bool -> C -> [PI.Piece]
commaSeq elems isVertical trailingComment = do
  let elems' = map (uncurry attachComment) elems
  commaSeq' elems' isVertical trailingComment

commaSeq' :: [D.Doc] -> Bool -> C -> [PI.Piece]
commaSeq' elems isVertical trailingComment = do
  let separator = getSeparator Comma
  case elems of
    [] ->
      [PI.inject $ C.toDoc trailingComment]
    [d] -> do
      if isVertical
        then
          [ PI.inject d,
            PI.inject $ D.text separator,
            PI.inject $ C.toDoc trailingComment
          ]
        else [PI.appendCommaIfVertical d, PI.inject $ C.toDoc trailingComment]
    d : rest -> do
      [PI.inject d, PI.delimiterLeftAligned $ D.text separator] ++ commaSeq' rest isVertical trailingComment

barSeq :: [(C, D.Doc)] -> Bool -> C -> [PI.Piece]
barSeq elems isVertical trailingComment = do
  case elems of
    [] ->
      if null trailingComment
        then [PI.inject D.Nil]
        else [PI.inject $ D.nest D.indent $ C.toDoc trailingComment]
    (c, d) : rest -> do
      let prefix = if isVertical then PI.inject $ D.text (getSeparator Bar <> " ") else PI.inject D.Nil
      let headElem = [PI.inject $ C.toDoc c, prefix, PI.inject (D.nest D.indent d)]
      let rest' = barSeq' rest trailingComment
      headElem ++ rest'

barSeq' :: [(C, D.Doc)] -> C -> [PI.Piece]
barSeq' elems trailingComment = do
  let separator = getSeparator Bar
  case elems of
    [] ->
      [PI.inject $ D.nest D.indent $ C.toDoc trailingComment]
    (c, d) : rest -> do
      [ PI.inject $ docFromClauseHeader c,
        PI.delimiterBar $ D.text separator,
        PI.inject $ D.nest D.indent d
        ]
        ++ barSeq' rest trailingComment

docFromClauseHeader :: C -> D.Doc
docFromClauseHeader c =
  if isBlank c
    then C.toDoc c
    else D.nest D.indent $ D.join [D.line, C.toDoc c]

docFromPrefix :: Series a -> D.Doc
docFromPrefix series =
  case prefix series of
    Nothing ->
      D.Nil
    Just (p, c) ->
      D.join [C.toHoistedDoc c, D.text p]

commaSeqHorizontal :: [D.Doc] -> [PI.Piece]
commaSeqHorizontal elems =
  case elems of
    [] ->
      []
    [d] -> do
      [PI.inject d]
    d : rest -> do
      [PI.inject d, PI.horizontal $ D.text ","] ++ commaSeqHorizontal rest

attachComment :: C -> D.Doc -> D.Doc
attachComment c doc =
  D.join [C.toDoc c, doc]
