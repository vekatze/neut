module Language.RawTerm.LetKind
  ( LetKind (..),
    MustIgnoreRelayedVars,
    toText,
    fromText,
  )
where

import Data.Text qualified as T

type MustIgnoreRelayedVars =
  Bool

data LetKind
  = Plain MustIgnoreRelayedVars
  | Noetic
  | Try
  | Bind

{-# INLINE toText #-}
toText :: LetKind -> T.Text
toText letKind =
  case letKind of
    Plain _ ->
      "let"
    Noetic ->
      "tie"
    Try ->
      "try"
    Bind ->
      "bind"

fromText :: T.Text -> Maybe LetKind
fromText t =
  case t of
    "let" ->
      return $ Plain False
    "tie" ->
      return Noetic
    "try" ->
      return Try
    "bind" ->
      return Bind
    _ ->
      Nothing
