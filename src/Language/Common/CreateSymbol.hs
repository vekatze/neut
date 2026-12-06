module Language.Common.CreateSymbol
  ( newAnonymousText,
    newIdentFromText,
    newIdentFromIdent,
    newTextFromText,
    newAnonymousIdent,
  )
where

import Data.Text qualified as T
import Gensym.Gensym
import Gensym.Handle
import Language.Common.Const
import Language.Common.Ident
import Language.Common.Ident.Reify qualified as Ident

{-# INLINE newAnonymousText #-}
newAnonymousText :: Handle -> IO T.Text
newAnonymousText h = do
  i <- newCount h
  return $ anonymousVarPrefix <> ";" <> T.pack (show i)

{-# INLINE newIdentFromText #-}
newIdentFromText :: Handle -> T.Text -> IO Ident
newIdentFromText h s = do
  i <- newCount h
  return $ I (s, i)

{-# INLINE newIdentFromIdent #-}
newIdentFromIdent :: Handle -> Ident -> IO Ident
newIdentFromIdent h x =
  newIdentFromText h (Ident.toText x)

{-# INLINE newTextFromText #-}
newTextFromText :: Handle -> T.Text -> IO T.Text
newTextFromText h base = do
  i <- newCount h
  return $ ";" <> base <> T.pack (show i)

{-# INLINE newAnonymousIdent #-}
newAnonymousIdent :: Handle -> IO Ident
newAnonymousIdent h = do
  text <- newAnonymousText h
  i <- newCount h
  return $ I (text, i)
