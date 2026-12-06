module Language.Common.CallConvSpec
  ( CallConvSpec (..),
    marks,
    types,
    traverseTypes,
  )
where

import Data.Foldable (toList)
import Language.Common.CallConv qualified as CC
import Language.Common.CallSite (IsDestinationCall, IsSourceArg)

data CallConvSpec t
  = AsMarked IsDestinationCall [IsSourceArg]
  | Resolved (CC.CallConv t)
  deriving (Eq, Show, Functor, Foldable, Traversable)

marks :: Int -> CallConvSpec t -> (IsDestinationCall, [IsSourceArg])
marks argCount spec =
  case spec of
    AsMarked isDestinationCall sourceArgs ->
      (isDestinationCall, take argCount $ sourceArgs ++ repeat False)
    Resolved conv ->
      (CC.isDestinationPassing conv, CC.sourceFlags argCount conv)

types :: CallConvSpec t -> [t]
types =
  toList

traverseTypes :: (Applicative f) => (a -> f b) -> CallConvSpec a -> f (CallConvSpec b)
traverseTypes f spec =
  case spec of
    AsMarked isDestinationCall sourceArgs ->
      pure $ AsMarked isDestinationCall sourceArgs
    Resolved conv ->
      Resolved <$> CC.traverseTypes f conv
