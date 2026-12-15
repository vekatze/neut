module Kernel.Elaborate.Internal.Unify
  ( unify,
    unifyCurrentConstraints,
  )
where

import App.App (App)
import App.Error qualified as E
import Control.Comonad.Cofree
import Control.Monad
import Control.Monad.Except (MonadError (throwError))
import Control.Monad.IO.Class
import Data.Containers.ListUtils (nubOrdOn)
import Data.HashMap.Strict qualified as Map
import Data.List (partition)
import Data.Set qualified as S
import Data.Text qualified as T
import Kernel.Common.Handle.Global.ModulePath qualified as ModulePath
import Kernel.Common.Handle.Global.WeakTypeDef qualified as WeakTypeDef
import Kernel.Elaborate.Constraint (SuspendedConstraint)
import Kernel.Elaborate.Constraint qualified as C
import Kernel.Elaborate.Handle
import Kernel.Elaborate.Internal.Handle.Constraint qualified as Constraint
import Kernel.Elaborate.Internal.Handle.Hole qualified as Hole
import Kernel.Elaborate.Internal.TypeMessage (describeTypeVars)
import Kernel.Elaborate.Stuck qualified as Stuck
import Kernel.Elaborate.TypeHoleSubst qualified as THS
import Language.Common.Arity qualified as Arity
import Language.Common.Attr.VarGlobal qualified as AttrVG
import Language.Common.AttrSpec qualified as AS
import Language.Common.Binder
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.HoleID qualified as HID
import Language.Common.Ident
import Language.Common.Ident.Reify qualified as Ident
import Language.Common.VarKind qualified as VK
import Language.WeakTerm.Eq qualified as WT
import Language.WeakTerm.FreeVars
import Language.WeakTerm.Holes
import Language.WeakTerm.Subst qualified as Subst
import Language.WeakTerm.ToText (makeMessageNaming, toTextTypeNamed)
import Language.WeakTerm.WeakTerm qualified as WT
import Logger.Hint
import Logger.Log qualified as L
import Logger.LogLevel qualified as L

unify :: Handle -> [C.Constraint] -> App THS.TypeHoleSubst
unify h constraintList = do
  susList <- unify' h constraintList
  case susList of
    [] ->
      liftIO $ Hole.getTypeSubst (holeHandle h)
    _ ->
      throwTypeErrors h susList

unifyCurrentConstraints :: Handle -> App THS.TypeHoleSubst
unifyCurrentConstraints h = do
  susList <- liftIO $ Constraint.getSuspendedConstraints (constraintHandle h)
  cs <- liftIO $ Constraint.get (constraintHandle h)
  susList' <- simplify h susList $ zip cs cs
  liftIO $ Constraint.set (constraintHandle h) []
  liftIO $ Constraint.setSuspendedConstraints (constraintHandle h) susList'
  liftIO $ Hole.getTypeSubst (holeHandle h)

unify' :: Handle -> [C.Constraint] -> App [SuspendedConstraint]
unify' h constraintList = do
  susList <- liftIO $ Constraint.getSuspendedConstraints (constraintHandle h)
  simplify h susList $ zip constraintList constraintList

throwTypeErrors :: Handle -> [SuspendedConstraint] -> App a
throwTypeErrors h susList = do
  sub <- liftIO $ Hole.getTypeSubst (holeHandle h)
  errorList <- mapM (\(C.SuspendedConstraint (_, (_, c))) -> constraintToRemark h sub c) susList
  throwError $ E.MakeError $ nubOrdOn getPositionAndContent errorList

getPositionAndContent :: L.Log -> (Maybe (FilePath, Loc), T.Text)
getPositionAndContent l = do
  let position = fmap (\(SavedHint m) -> (hintFilePath m, hintLocation m)) (L.position l)
  (position, L.content l)

constraintToRemark :: Handle -> THS.TypeHoleSubst -> C.Constraint -> App L.Log
constraintToRemark h sub c = do
  case c of
    C.Eq expected found -> do
      expected' <- fillAsMuchAsPossible h sub expected >>= fillAttrHoles h
      found' <- fillAsMuchAsPossible h sub found >>= fillAttrHoles h
      message <- liftIO $ makeEqErrorMessage h expected' found'
      return $ L.newLog (WT.getTypeHint found) L.Error message

fillAsMuchAsPossible :: Handle -> THS.TypeHoleSubst -> WT.WeakType -> App WT.WeakType
fillAsMuchAsPossible h sub e = do
  if THS.fillableType e sub
    then fillType h sub e >>= fillAsMuchAsPossible h sub
    else return e

fillAttrHoles :: Handle -> WT.WeakType -> App WT.WeakType
fillAttrHoles h (m :< t) = do
  t' <- traverse (fillAttrHoles h) t
  case t' of
    WT.Pi piKind piAttrs impParams expParams defaultParams cod -> do
      piAttrs' <- liftIO $ Hole.resolveAttrSpec (holeHandle h) piAttrs
      return $ m :< WT.Pi piKind piAttrs' impParams expParams defaultParams cod
    WT.Code attrs inner -> do
      attrs' <- liftIO $ Hole.resolveAttrSpec (holeHandle h) attrs
      return $ m :< WT.Code attrs' inner
    _ ->
      return $ m :< t'

makeEqErrorMessage :: Handle -> WT.WeakType -> WT.WeakType -> IO T.Text
makeEqErrorMessage h expected found = do
  let showCanonicalDD = ModulePath.renderCanonicalDD (modulePathMap h)
  let collidingNameSet = collidingNames expected found
  let showCollidingDD dd = if S.member dd collidingNameSet then showCanonicalDD dd else DD.localLocator dd
  let naming = makeMessageNaming [expected, found]
  let renderWith showDD = (toTextTypeNamed showDD naming expected, toTextTypeNamed showDD naming found)
  let (expected', found') =
        firstDistinctRendering
          (renderWith showCanonicalDD)
          [renderWith DD.localLocator, renderWith showCollidingDD]
  description <- describeTypeVars h naming
  return $ "Expected:\n  " <> expected' <> "\nFound:\n  " <> found' <> description

firstDistinctRendering :: (T.Text, T.Text) -> [(T.Text, T.Text)] -> (T.Text, T.Text)
firstDistinctRendering fallback renderingList =
  case renderingList of
    [] ->
      fallback
    rendering@(expected, found) : rest ->
      if expected /= found
        then rendering
        else firstDistinctRendering fallback rest

collidingNames :: WT.WeakType -> WT.WeakType -> S.Set DD.DefiniteDescription
collidingNames expected found = do
  let allDDs = collectGlobalDDs expected ++ collectGlobalDDs found
  let grouped = Map.fromListWith S.union [(DD.localLocator dd, S.singleton dd) | dd <- allDDs]
  S.fromList [dd | (_, dds) <- Map.toList grouped, S.size dds > 1, dd <- S.toList dds]

collectGlobalDDs :: WT.WeakType -> [DD.DefiniteDescription]
collectGlobalDDs ty =
  case ty of
    _ :< WT.TyVarGlobal _ dd ->
      [dd]
    _ :< WT.TyApp t args ->
      collectGlobalDDs t ++ concatMap collectGlobalDDs args
    _ :< WT.Pi _ _ impParams expParams defaultParams cod ->
      concatMap (\(_, _, _, t) -> collectGlobalDDs t) (impParams ++ expParams ++ defaultParams)
        ++ collectGlobalDDs cod
    _ :< WT.Data _ dd args ->
      dd : concatMap collectGlobalDDs args
    _ :< WT.Box t ->
      collectGlobalDDs t
    _ :< WT.BoxNoema t ->
      collectGlobalDDs t
    _ :< WT.Embed t ->
      collectGlobalDDs t
    _ :< WT.Code _ t ->
      collectGlobalDDs t
    _ :< WT.Resource dd _ ->
      [dd]
    _ :< WT.TypeHole _ args ->
      concatMap collectGlobalDDs args
    _ ->
      []

detectPossibleInfiniteLoop :: Handle -> C.Constraint -> App ()
detectPossibleInfiniteLoop h c = do
  let Handle {reductionLimit, currentStep} = h
  when (reductionLimit < currentStep) $ do
    sub <- liftIO $ Hole.getTypeSubst (holeHandle h)
    l <- constraintToRemark h sub c
    let suffix = "\n(Exceeded the reduction limit of " <> T.pack (show reductionLimit) <> ")"
    throwError $ E.MakeError [l {L.content = L.content l <> suffix}]

simplify :: Handle -> [SuspendedConstraint] -> [(C.Constraint, C.Constraint)] -> App [SuspendedConstraint]
simplify h susList constraintList =
  case constraintList of
    [] ->
      return susList
    headConstraint@(C.Eq expected found, orig) : cs -> do
      detectPossibleInfiniteLoop h orig
      if WT.eqType expected found
        then simplify h susList cs
        else do
          let suspend = simplify h (C.SuspendedConstraint (S.union (holesType expected) (holesType found), headConstraint) : susList) cs
          case (expected, found) of
            (_ :< WT.Pi piKind1 attrs1 impParams1 expParams1 defaultParams1 cod1, _ :< WT.Pi piKind2 attrs2 impParams2 expParams2 defaultParams2 cod2)
              | piKind1 == piKind2,
                -- `source` is part of the type, and unification on it is exact.
                map isSourceBinder expParams1 == map isSourceBinder expParams2,
                map binderTypeAttrs impParams1 == map binderTypeAttrs impParams2,
                length impParams1 == length impParams2,
                sameDefaultParams defaultParams1 defaultParams2,
                length expParams1 == length expParams2 -> do
                  attrsAgree <- unifyAttrs h attrs1 attrs2
                  if attrsAgree
                    then do
                      let types1 = map getBinderType (expParams1 ++ defaultParams1) ++ [cod1]
                      let types2 = map getBinderType (expParams2 ++ defaultParams2) ++ [cod2]
                      cs' <- liftIO $ simplifyBinder h orig (impParams1, types1) (impParams2, types2)
                      simplify h susList $ cs' ++ cs
                    else suspend
            (_ :< WT.Data _ name1 es1, _ :< WT.Data _ name2 es2)
              | name1 == name2,
                length es1 == length es2 -> do
                  let cs' = map (,orig) (zipWith C.Eq es1 es2)
                  simplify h susList $ cs' ++ cs
            (_ :< WT.Box t1, _ :< WT.Box t2) ->
              simplify h susList $ (C.Eq t1 t2, orig) : cs
            (_ :< WT.BoxNoema t1, _ :< WT.BoxNoema t2) ->
              simplify h susList $ (C.Eq t1 t2, orig) : cs
            (_ :< WT.Embed t1, _ :< WT.Embed t2) ->
              simplify h susList $ (C.Eq t1 t2, orig) : cs
            (_ :< WT.Code attrs1 t1, _ :< WT.Code attrs2 t2) -> do
              attrsAgree <- unifyAttrs h attrs1 attrs2
              if attrsAgree
                then simplify h susList $ (C.Eq t1 t2, orig) : cs
                else suspend
            (t1, t2) -> do
              sub <- liftIO $ Hole.getTypeSubst (holeHandle h)
              let fvs1 = freeVarsType t1
              let fvs2 = freeVarsType t2
              let holes1 = holesType t1
              let holes2 = holesType t2
              case (lookupAnyType (S.toList holes1) sub, lookupAnyType (S.toList holes2) sub) of
                (Just (hole1, (xs1, body1)), Just (hole2, (xs2, body2))) -> do
                  let s1 = THS.singleton hole1 xs1 body1
                  let s2 = THS.singleton hole2 xs2 body2
                  t1' <- fillType h s1 t1
                  t2' <- fillType h s2 t2
                  simplify h susList $ (C.Eq t1' t2', orig) : cs
                (Just (hole1, (xs1, body1)), Nothing) -> do
                  let s1 = THS.singleton hole1 xs1 body1
                  t1' <- fillType h s1 t1
                  simplify h susList $ (C.Eq t1' t2, orig) : cs
                (Nothing, Just (hole2, (xs2, body2))) -> do
                  let s2 = THS.singleton hole2 xs2 body2
                  t2' <- fillType h s2 t2
                  simplify h susList $ (C.Eq t1 t2', orig) : cs
                (Nothing, Nothing) -> do
                  defMap <- liftIO $ WeakTypeDef.get (weakTypeDefHandle h)
                  case (Stuck.asStuckType t1, Stuck.asStuckType t2) of
                    (Just (Stuck.Hole hole1 ies1, _ :< Stuck.Base), _)
                      | Just xss1 <- mapM asIdentType ies1,
                        Just argSet1 <- toLinearIdentSet xss1,
                        hole1 `S.notMember` holes2,
                        fvs2 `S.isSubsetOf` argSet1 ->
                          resolveHole h susList hole1 xss1 t2 cs
                    (_, Just (Stuck.Hole hole2 ies2, _ :< Stuck.Base))
                      | Just xss2 <- mapM asIdentType ies2,
                        Just argSet2 <- toLinearIdentSet xss2,
                        hole2 `S.notMember` holes1,
                        fvs1 `S.isSubsetOf` argSet2 ->
                          resolveHole h susList hole2 xss2 t1 cs
                    (Just (Stuck.Hole hole1 ies1, _ :< Stuck.App (_ :< Stuck.Base) args1), _)
                      | Just xss1 <- mapM asIdentType ies1,
                        Just _ <- toLinearIdentSet xss1,
                        hole1 `S.notMember` holes2,
                        Just (typeCons, args2) <- asAppliedTypeConstructor t2,
                        length args1 == length args2 ->
                          resolveHole h susList hole1 xss1 typeCons $ map (,orig) (zipWith C.Eq args1 args2) ++ cs
                    (_, Just (Stuck.Hole hole2 ies2, _ :< Stuck.App (_ :< Stuck.Base) args2))
                      | Just xss2 <- mapM asIdentType ies2,
                        Just _ <- toLinearIdentSet xss2,
                        hole2 `S.notMember` holes1,
                        Just (typeCons, args1) <- asAppliedTypeConstructor t1,
                        length args1 == length args2 ->
                          resolveHole h susList hole2 xss2 typeCons $ map (,orig) (zipWith C.Eq args1 args2) ++ cs
                    (Just (Stuck.VarLocal x1, ctx1), Just (Stuck.VarLocal x2, ctx2))
                      | x1 == x2,
                        Just pairList <- Stuck.asPairList ctx1 ctx2 ->
                          simplify h susList $ map (,orig) pairList ++ cs
                    (Just (Stuck.VarGlobal g1, ctx1), Just (Stuck.VarGlobal g2, ctx2))
                      | g1 == g2,
                        Nothing <- Map.lookup g1 defMap,
                        Just pairList <- Stuck.asPairList ctx1 ctx2 ->
                          simplify h susList $ map (,orig) pairList ++ cs
                      | g1 == g2,
                        Just lam <- Map.lookup g1 defMap -> do
                          let h' = increment h
                          mt1' <- liftIO $ Stuck.resume (substHandle h) lam ctx1
                          mt2' <- liftIO $ Stuck.resume (substHandle h) lam ctx2
                          case (mt1', mt2') of
                            (Just t1', Just t2') -> do
                              simplify h' susList $ (C.Eq t1' t2', orig) : cs
                            _ ->
                              suspend
                      | Just lam1 <- Map.lookup g1 defMap,
                        Just lam2 <- Map.lookup g2 defMap -> do
                          let h' = increment h
                          mt1' <- liftIO $ Stuck.resume (substHandle h) lam1 ctx1
                          mt2' <- liftIO $ Stuck.resume (substHandle h) lam2 ctx2
                          case (mt1', mt2') of
                            (Just t1', Just t2') -> do
                              simplify h' susList $ (C.Eq t1' t2', orig) : cs
                            _ ->
                              suspend
                    (Just (Stuck.VarGlobal g1, ctx1), _)
                      | Just lam <- Map.lookup g1 defMap -> do
                          let h' = increment h
                          mt1' <- liftIO $ Stuck.resume (substHandle h) lam ctx1
                          case mt1' of
                            Just t1' -> do
                              simplify h' susList $ (C.Eq t1' t2, orig) : cs
                            Nothing -> do
                              suspend
                    (_, Just (Stuck.VarGlobal g2, ctx2))
                      | Just lam <- Map.lookup g2 defMap -> do
                          let h' = increment h
                          mt2' <- liftIO $ Stuck.resume (substHandle h) lam ctx2
                          case mt2' of
                            Just t2' -> do
                              simplify h' susList $ (C.Eq t1 t2', orig) : cs
                            Nothing -> do
                              suspend
                    _ -> do
                      suspend

unifyAttrs :: Handle -> AS.AttrSpec -> AS.AttrSpec -> App Bool
unifyAttrs h attrs1 attrs2 = do
  attrs1' <- liftIO $ Hole.resolveAttrSpec (holeHandle h) attrs1
  attrs2' <- liftIO $ Hole.resolveAttrSpec (holeHandle h) attrs2
  case (attrs1', attrs2') of
    (AS.Inferred hole1, AS.Inferred hole2)
      | hole1 == hole2 ->
          return True
    (AS.Inferred hole1, _) -> do
      liftIO $ Hole.insertAttrSubst (holeHandle h) hole1 attrs2'
      return True
    (_, AS.Inferred hole2) -> do
      liftIO $ Hole.insertAttrSubst (holeHandle h) hole2 attrs1'
      return True
    (AS.Declared s1, AS.Declared s2) ->
      return $ s1 == s2

{-# INLINE resolveHole #-}
resolveHole ::
  Handle ->
  [SuspendedConstraint] ->
  HID.HoleID ->
  [Ident] ->
  WT.WeakType ->
  [(C.Constraint, C.Constraint)] ->
  App [SuspendedConstraint]
resolveHole h susList hole1 xs e2' cs = do
  liftIO $ Hole.insertTypeSubst (holeHandle h) hole1 xs e2'
  let (susList1, susList2) = partition (\(C.SuspendedConstraint (hs, _)) -> S.member hole1 hs) susList
  let susList1' = map (\(C.SuspendedConstraint (_, c)) -> c) susList1
  simplify h susList2 $ reverse susList1' ++ cs

simplifyBinder ::
  Handle ->
  C.Constraint ->
  ([BinderF WT.WeakType], [WT.WeakType]) ->
  ([BinderF WT.WeakType], [WT.WeakType]) ->
  IO [(C.Constraint, C.Constraint)]
simplifyBinder h orig (impParams1, types1) (impParams2, types2) = do
  let impConstraints = zipWith (\(_, _, _, t1) (_, _, _, t2) -> (C.Eq t1 t2, orig)) impParams1 impParams2
  let typeVars1 = map (\(m1, _, x1, _) -> m1 :< WT.TyVar x1) impParams1
  let sub = Subst.makeTypeSubst (map getBinderIdent impParams2) typeVars1
  constraints <- forM (zip types1 types2) $ \(t1, t2) -> do
    t2' <- Subst.substType (substHandle h) sub t2
    return (C.Eq t1 t2', orig)
  return $ impConstraints ++ constraints

asAppliedTypeConstructor :: WT.WeakType -> Maybe (WT.WeakType, [WT.WeakType])
asAppliedTypeConstructor t =
  case t of
    m :< WT.Data _ name args ->
      Just (m :< WT.TyVarGlobal (AttrVG.new (Arity.fromInt (length args))) name, args)
    _ ->
      Nothing

asIdentType :: WT.WeakType -> Maybe Ident
asIdentType e =
  case e of
    _ :< WT.TyVar x ->
      return x
    _ ->
      Nothing

{-# INLINE toLinearIdentSet #-}
toLinearIdentSet :: [Ident] -> Maybe (S.Set Ident)
toLinearIdentSet xs =
  toLinearIdentSet' xs S.empty

toLinearIdentSet' :: [Ident] -> S.Set Ident -> Maybe (S.Set Ident)
toLinearIdentSet' xs acc =
  case xs of
    [] ->
      return acc
    x : rest
      | x `S.member` acc ->
          Nothing
      | otherwise ->
          toLinearIdentSet' rest (S.insert x acc)

lookupAnyType :: [HID.HoleID] -> THS.TypeHoleSubst -> Maybe (HID.HoleID, ([Ident], WT.WeakType))
lookupAnyType is sub =
  case is of
    [] ->
      Nothing
    j : js ->
      case THS.lookup j sub of
        Just v ->
          Just (j, v)
        _ ->
          lookupAnyType js sub

isSourceBinder :: BinderF WT.WeakType -> Bool
isSourceBinder (_, k, _, _) =
  VK.isSource k

binderTypeAttrs :: BinderF WT.WeakType -> [VK.TypeAttr]
binderTypeAttrs (_, k, _, _) =
  VK.attrList k

sameDefaultParams :: [BinderF WT.WeakType] -> [BinderF WT.WeakType] -> Bool
sameDefaultParams defaultParams1 defaultParams2 =
  length defaultParams1 == length defaultParams2
    && and (zipWith (\(_, k1, x1, _) (_, k2, x2, _) -> VK.withoutCopy k1 == VK.withoutCopy k2 && Ident.toText x1 == Ident.toText x2) defaultParams1 defaultParams2)

increment :: Handle -> Handle
increment h = do
  h {currentStep = currentStep h + 1}
