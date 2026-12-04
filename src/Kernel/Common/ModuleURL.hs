module Kernel.Common.ModuleURL
  ( ModuleURL,
    toText,
    fromText,
  )
where

import Data.Text qualified as T
import Network.URI (URI (..), URIAuth (..), parseAbsoluteURI)

newtype ModuleURL
  = ModuleURL T.Text
  deriving (Show, Ord, Eq)

toText :: ModuleURL -> T.Text
toText (ModuleURL url) =
  url

fromText :: T.Text -> Either T.Text ModuleURL
fromText text =
  case parseAbsoluteURI (T.unpack text) of
    Just URI {uriScheme = "https:", uriAuthority = Just URIAuth {uriRegName}}
      | not (null uriRegName) ->
          Right $ ModuleURL text
    _ ->
      Left $ "The URL of a module must be an https URL, but found: " <> text
