module Kernel.Elaborate.Internal.WeakTerm.Fill
  ( Handle,
    new,
    fillType,
  )
where

import App.App (App)
import Control.Comonad.Cofree
import Control.Monad
import Control.Monad.IO.Class
import Data.Text qualified as T
import Kernel.Elaborate.TypeHoleSubst qualified as THS
import Language.WeakTerm.Subst qualified as Subst
import Language.WeakTerm.ToText qualified as WT
import Language.WeakTerm.WeakTerm qualified as WT
import Prelude hiding (lookup)

newtype Handle = Handle
  { substHandle :: Subst.Handle
  }

new :: Subst.Handle -> Handle
new substHandle = do
  Handle {..}

fillType :: Handle -> THS.TypeHoleSubst -> WT.WeakType -> App WT.WeakType
fillType h holeSubst ty =
  case ty of
    m :< WT.TypeHole i es -> do
      es' <- mapM (fillType h holeSubst) es
      case THS.lookup i holeSubst of
        Just (xs, body)
          | length xs == length es' -> do
              let sub = Subst.makeTypeSubst xs es'
              liftIO (Subst.substType (substHandle h) sub body)
          | otherwise -> do
              let tyText = WT.toTextType ty
              error $
                "Rule.WeakTerm.Fill (assertion failure; arity mismatch)\nhole = ?M"
                  ++ show i
                  ++ "("
                  ++ show xs
                  ++ ")\nhole id = "
                  ++ show i
                  ++ "\ninput: "
                    <> T.unpack tyText
        Nothing ->
          return $ m :< WT.TypeHole i es'
    m :< node ->
      (m :<) <$> WT.traverseTypeApp (fillType h holeSubst) node
