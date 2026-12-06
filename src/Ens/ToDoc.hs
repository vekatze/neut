module Ens.ToDoc (toText) where

import Control.Comonad.Cofree
import Data.Char (isSpace)
import Data.Text qualified as T
import Ens.Ens
import Language.Common.Text.Util (printText)
import PrettyPrinter.Doc qualified as D
import SyntaxTree.C
import SyntaxTree.Series.ToDoc qualified as SE

toText :: FullEns -> T.Text
toText (leadingComments, (ens, trailingComments)) = do
  let header = docsFromComment leadingComments ++ [D.line]
  let body = [toDoc ens]
  let footer = docsFromComment trailingComments ++ [D.line]
  T.dropWhile isSpace $ D.layout $ D.join $ header ++ body ++ footer

toDoc :: Ens -> D.Doc
toDoc ens =
  case ens of
    _ :< Int x ->
      D.text $ T.pack (show x)
    _ :< Float x ->
      D.text $ T.pack (show x)
    _ :< Bool x -> do
      if x
        then D.text "true"
        else D.text "false"
    _ :< String x ->
      D.text $ "\"" <> printText x <> "\""
    _ :< List xs -> do
      let xs' = fmap toDoc xs
      SE.toDoc xs'
    _ :< Dictionary dict -> do
      SE.toDoc $ fmap docFromDictItem dict

docFromDictItem :: (T.Text, Ens) -> D.Doc
docFromDictItem (k, v) =
  D.join [D.text k, D.text " ", toDoc v]

docsFromComment :: C -> [D.Doc]
docsFromComment c = do
  concatMap (\com -> [D.line, D.comment com]) $ filter (/= LineBreak) c
