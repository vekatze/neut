module Kernel.Elaborate.Internal.EnsureEmbeddable (ensureEmbeddable) where

import App.App (App)
import App.Run (raiseError)
import Control.Comonad.Cofree
import Control.Monad
import Control.Monad.IO.Class (liftIO)
import Data.IntMap qualified as IntMap
import Data.Set qualified as S
import Data.Text qualified as T
import Kernel.Elaborate.Handle qualified as ElaborateHandle
import Kernel.Elaborate.Internal.TypeUtil qualified as TypeUtil
import Language.Common.Binder
import Language.Common.DataInfo qualified as DI
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.Ident (Ident)
import Language.Common.Ident.Reify qualified as Ident
import Language.Common.LowMagic qualified as LM
import Language.Common.Magic qualified as M
import Language.Term.Children (termChildren)
import Language.Term.FreeVars qualified as TM
import Language.Term.PrimValue qualified as PV
import Language.Term.Subst qualified as Subst
import Language.Term.Term qualified as TM
import Language.Term.TraceSites qualified as TraceSites
import Language.Term.Weaken (weakenType)
import Language.WeakTerm.ToText (toTextType)
import Logger.Hint

type LocalCaptures =
  IntMap.IntMap (S.Set Ident)

ensureEmbeddable :: ElaborateHandle.Handle -> TM.Term -> App ()
ensureEmbeddable h =
  ensureEmbeddable' h IntMap.empty

ensureEmbeddable' :: ElaborateHandle.Handle -> LocalCaptures -> TM.Term -> App ()
ensureEmbeddable' h localCaptures term@(m :< node) =
  case node of
    TM.EmbedIntro body -> do
      forM_ (S.toList $ getCapturedVars localCaptures (TM.freeVars term)) $ \x ->
        raiseError m $ "`embed` cannot capture the variable `" <> Ident.toText x <> "`"
      ensureStaticTerm h m localCaptures body
    TM.LetRec _ _ mxt impParams expParams defaultParams body _ ->
      mapM_ (ensureEmbeddable' h (insertLocalCaptures localCaptures mxt impParams expParams defaultParams body)) $ termChildren node
    _ ->
      mapM_ (ensureEmbeddable' h localCaptures) $ termChildren node

getCapturedVars :: LocalCaptures -> S.Set Ident -> S.Set Ident
getCapturedVars localCaptures xs =
  S.unions $ map (\x -> IntMap.findWithDefault (S.singleton x) (Ident.toInt x) localCaptures) $ S.toList xs

insertLocalCaptures ::
  LocalCaptures ->
  BinderF TM.Type ->
  [BinderF TM.Type] ->
  [BinderF TM.Type] ->
  [(BinderF TM.Type, TM.Term)] ->
  TM.Term ->
  LocalCaptures
insertLocalCaptures localCaptures mxt@(_, _, x, _) impParams expParams defaultParams body = do
  let captured = getCapturedVars localCaptures $ TM.freeVarsLocalDef mxt impParams expParams defaultParams body
  IntMap.insert (Ident.toInt x) captured localCaptures

ensureStaticTerm :: ElaborateHandle.Handle -> Hint -> LocalCaptures -> TM.Term -> App ()
ensureStaticTerm h m localCaptures term@(_ :< node) =
  case node of
    TM.DataIntro _ _ dataArgs consImpArgs _ -> do
      mapM_ (ensureEvaluatedType h m) (dataArgs ++ consImpArgs)
      mapM_ (ensureStaticTerm h m localCaptures) $ termChildren node
    TM.BoxIntroLift _ body ->
      ensureStaticTerm h m localCaptures body
    TM.EmbedIntro body ->
      ensureStaticTerm h m localCaptures body
    TM.Prim primValue ->
      case primValue of
        PV.Op {} ->
          raiseNonStatic m "a primitive operation"
        _ ->
          return ()
    TM.PiIntro {} ->
      mapM_ (ensureEmbeddable' h localCaptures) $ termChildren node
    TM.LetRec _ _ mxt impParams expParams defaultParams body cont -> do
      let localCaptures' = insertLocalCaptures localCaptures mxt impParams expParams defaultParams body
      mapM_ (ensureEmbeddable' h localCaptures') $ map snd defaultParams ++ [body]
      ensureStaticTerm h m localCaptures' cont
    TM.VarGlobal {} ->
      return ()
    TM.TauIntro ty ->
      ensureEvaluatedType h m ty
    TM.CodeIntro {} ->
      mapM_ (ensureEmbeddable' h localCaptures) $ termChildren node
    TM.Invoke _ body ->
      ensureStaticTerm h m localCaptures body
    TM.Magic _ (M.LowMagic (LM.OpaqueValue body)) ->
      ensureStaticTerm h m localCaptures body
    TM.Var x
      | IntMap.member (Ident.toInt x) localCaptures ->
          return ()
      | otherwise ->
          raiseNonStatic m "a variable"
    _ ->
      case TraceSites.findBlocker term of
        Just blocker ->
          ElaborateHandle.raiseBlockedValue h m blocker
        Nothing ->
          raiseNonStatic m "a term that is not a value"

raiseNonStatic :: Hint -> T.Text -> App a
raiseNonStatic m description =
  raiseError m $ "Expected a compile-time value, but got " <> description

ensureEvaluatedType :: ElaborateHandle.Handle -> Hint -> TM.Type -> App ()
ensureEvaluatedType h m ty = do
  stuckOrNone <- stuckTypeOf h m S.empty ty
  case stuckOrNone of
    Nothing ->
      return ()
    Just stuck ->
      raiseError m $
        "Expected a compile-time value, but the type `"
          <> toTextType (weakenType stuck)
          <> "` in it isn't evaluated"

stuckTypeOf ::
  ElaborateHandle.Handle ->
  Hint ->
  S.Set DD.DefiniteDescription ->
  TM.Type ->
  App (Maybe TM.Type)
stuckTypeOf h m visited ty0 = do
  ty <- TypeUtil.inlineType h m ty0
  case ty of
    _ :< TM.Tau ->
      return Nothing
    _ :< TM.PrimType {} ->
      return Nothing
    _ :< TM.Void ->
      return Nothing
    _ :< TM.Resource {} ->
      return Nothing
    _ :< TM.TyVarGlobal {} ->
      return Nothing
    _ :< TM.Pi _ _ impParams expParams defaultParams cod -> do
      let binderTypes = map getBinderType $ impParams ++ expParams ++ defaultParams
      stuckTypeOfList h m visited $ binderTypes ++ [cod]
    _ :< TM.Box t ->
      stuckTypeOf h m visited t
    _ :< TM.BoxNoema t ->
      stuckTypeOf h m visited t
    _ :< TM.Embed t ->
      stuckTypeOf h m visited t
    _ :< TM.Code _ t ->
      stuckTypeOf h m visited t
    _ :< TM.Data _ dataName dataArgs -> do
      stuckOrNone <- stuckTypeOfList h m visited dataArgs
      case stuckOrNone of
        Just stuck ->
          return $ Just stuck
        Nothing
          | S.member dataName visited ->
              return Nothing
          | otherwise -> do
              consInfoList <- TypeUtil.instantiateConsInfoList h m dataName dataArgs
              consParamTypes <- liftIO $ concat <$> mapM (fieldTypesOfValue h) consInfoList
              stuckTypeOfList h m (S.insert dataName visited) consParamTypes
    _ ->
      return $ Just ty

fieldTypesOfValue :: ElaborateHandle.Handle -> DI.ConsInfo (BinderF TM.Type) -> IO [TM.Type]
fieldTypesOfValue h consInfo = do
  let evaluated = map (\(mx, _, x, _) -> (Ident.toInt x, Subst.TypeValue (mx :< TM.Tau))) $ DI.consImpParams consInfo
  let sub = IntMap.fromList evaluated
  mapM (\(_, _, _, t) -> Subst.substType (Subst.new (ElaborateHandle.gensymHandle h)) sub t) $ DI.consParams consInfo

stuckTypeOfList ::
  ElaborateHandle.Handle ->
  Hint ->
  S.Set DD.DefiniteDescription ->
  [TM.Type] ->
  App (Maybe TM.Type)
stuckTypeOfList h m visited ts =
  case ts of
    [] ->
      return Nothing
    t : rest -> do
      stuckOrNone <- stuckTypeOf h m visited t
      case stuckOrNone of
        Just stuck ->
          return $ Just stuck
        Nothing ->
          stuckTypeOfList h m visited rest
