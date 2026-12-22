module Kernel.Parse.Internal.Discern.PatternMatrix
  ( compilePatternMatrix,
    ensurePatternMatrixSanity,
  )
where

import App.App (App)
import App.Run (raiseError)
import Control.Comonad.Cofree hiding (section)
import Control.Monad
import Control.Monad.Except (liftEither)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Data.Foldable (toList)
import Data.HashMap.Strict qualified as Map
import Data.IORef
import Data.Maybe (catMaybes)
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Vector qualified as V
import Kernel.Common.Handle.Global.ModulePath (renderDD)
import Kernel.Common.Handle.Local.Tag qualified as Tag
import Kernel.Parse.Internal.Discern.Fallback qualified as PATF
import Kernel.Parse.Internal.Discern.Handle qualified as H
import Kernel.Parse.Internal.Discern.Noema
import Kernel.Parse.Internal.Discern.Specialize qualified as PATS
import Kernel.Parse.Pattern qualified as PAT
import Kernel.Parse.Vector qualified as V
import Language.Common.Arity qualified as Arity
import Language.Common.Binder
import Language.Common.CreateSymbol qualified as Gensym
import Language.Common.DecisionTree qualified as DT
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.Ident
import Language.Common.Ident.Reify qualified as Ident
import Language.Common.Literal qualified as L
import Language.Common.Noema qualified as N
import Language.Common.VarKind qualified as VK
import Language.WeakTerm.CreateHole qualified as WT
import Language.WeakTerm.WeakPrimValue qualified as WPV
import Language.WeakTerm.WeakTerm qualified as WT
import Logger.Hint

-- This translation is based on:
--   https://dl.acm.org/doi/10.1145/1411304.1411311
compilePatternMatrix ::
  H.Handle ->
  Hint ->
  N.IsNoetic ->
  V.Vector (Hint, Ident) ->
  PAT.PatternMatrix Clause ->
  App (DT.DecisionTree WT.WeakType WT.WeakTerm)
compilePatternMatrix h m isNoetic occurrences mat = do
  let rows = PAT.getRows mat
  let indexedRows = zip [0 ..] rows
  selector <- compileRows h True occurrences $ map (toSelectorRow m) indexedRows
  let leafIndices = getLeafIndices selector
  let reachableIndices = S.fromList leafIndices
  ensureClauseReachability indexedRows reachableIndices
  let hasDuplicateIndices = length leafIndices > S.size reachableIndices
  if hasDuplicateIndices
    then do
      tag <- liftIO $ Gensym.newIdentFromText (H.gensymHandle h) "tag"
      let tagType = WT.intType m
      clauseList <- mapM (compileSelectedRow h isNoetic occurrences) indexedRows
      return $
        DT.Select (m, VK.normal, tag, tagType) selector $
          DT.Switch (tag, tagType) (DT.Unreachable, clauseList)
    else compileRows h isNoetic occurrences rows

type Clause =
  ([Ident], [(BinderF WT.WeakType, WT.WeakTerm)], WT.WeakTerm)

type ClauseRow =
  PAT.PatternRow Clause

type ClauseIndex =
  Integer

toSelectorRow :: Hint -> (ClauseIndex, ClauseRow) -> ClauseRow
toSelectorRow m (i, (patterns, _)) =
  (fmap (fmap PAT.eraseBinders) patterns, ([], [], m :< WT.Prim (WPV.Int (WT.intType m) i)))

getLeafIndices :: DT.DecisionTree WT.WeakType WT.WeakTerm -> [ClauseIndex]
getLeafIndices selector =
  [i | _ :< WT.Prim (WPV.Int _ i) <- toList selector]

ensureClauseReachability :: [(ClauseIndex, ClauseRow)] -> S.Set ClauseIndex -> App ()
ensureClauseReachability indexedRows reachableIndices =
  forM_ indexedRows $ \(i, (patterns, (_, _, mBody :< _))) ->
    when (S.notMember i reachableIndices) $
      raiseError (maybe mBody (fst . fst) (V.uncons patterns)) "This clause is unreachable"

compileSelectedRow ::
  H.Handle ->
  N.IsNoetic ->
  V.Vector (Hint, Ident) ->
  (ClauseIndex, ClauseRow) ->
  App (DT.Case WT.WeakType WT.WeakTerm)
compileSelectedRow h isNoetic occurrences (i, row@(_, (_, _, mBody :< _))) =
  DT.LiteralCase mBody (L.Int i) <$> compileRows h isNoetic occurrences [row]

compileRows ::
  H.Handle ->
  N.IsNoetic ->
  V.Vector (Hint, Ident) ->
  [ClauseRow] ->
  App (DT.DecisionTree WT.WeakType WT.WeakTerm)
compileRows h isNoetic occurrences rows = do
  consCaseVarsRef <- liftIO $ newIORef Map.empty
  compilePatternMatrix' h consCaseVarsRef isNoetic occurrences $ PAT.new rows

data ConsCaseVars = ConsCaseVars
  { consImpVars :: [Ident],
    consVars :: [Ident]
  }

type ConsCaseVarsRef =
  IORef (Map.HashMap (Int, DD.DefiniteDescription) ConsCaseVars)

getConsCaseVars :: H.Handle -> ConsCaseVarsRef -> Ident -> PAT.ConsInfo -> IO ConsCaseVars
getConsCaseVars h consCaseVarsRef cursor (PAT.ConsInfo {consDD, dataArity, consArity, consImpParamNames, impBinders}) = do
  let key = (Ident.toInt cursor, consDD)
  known <- readIORef consCaseVarsRef
  case Map.lookup key known of
    Just vars ->
      return vars
    Nothing -> do
      let consImpParams = drop (Arity.reify dataArity) impBinders
      let toConsImpName declared named = maybe declared (Ident.toText . snd) named
      let consImpNames = zipWith toConsImpName consImpParamNames consImpParams
      consImpVars <- mapM (Gensym.newIdentFromText (H.gensymHandle h)) consImpNames
      consVars <- mapM (const $ Gensym.newIdentFromText (H.gensymHandle h) "cvar") [1 .. Arity.reify consArity]
      let vars = ConsCaseVars {consImpVars, consVars}
      modifyIORef' consCaseVarsRef $ Map.insert key vars
      return vars

compilePatternMatrix' ::
  H.Handle ->
  ConsCaseVarsRef ->
  N.IsNoetic ->
  V.Vector (Hint, Ident) ->
  PAT.PatternMatrix Clause ->
  App (DT.DecisionTree WT.WeakType WT.WeakTerm)
compilePatternMatrix' h consCaseVarsRef isNoetic occurrences mat =
  case PAT.unconsRow mat of
    Nothing ->
      return DT.Unreachable
    Just (row, _) ->
      case PAT.getClauseBody row of
        Right (usedVars, (freedVars, innerLetSeq, body)) -> do
          let occurrences' = map (\(mo, o) -> mo :< WT.Var o) $ V.toList occurrences
          cursorVars <- liftIO $ mapM (castToNoemaIfNecessary h isNoetic) occurrences'
          letSeq <- liftIO $ asLetSeq h $ zip usedVars cursorVars
          return $ DT.Leaf freedVars $ WT.fromLetSeq (letSeq ++ innerLetSeq) body
        Left (mCol, i) -> do
          if i > 0
            then do
              occurrences' <- liftEither $ V.swap mCol i occurrences
              mat' <- liftEither $ PAT.swapColumn mCol i mat
              compilePatternMatrix' h consCaseVarsRef isNoetic occurrences' mat'
            else do
              let headConstructors = PAT.getHeadConstructors mat
              let (mCursor, cursor) = V.head occurrences
              clauseList <- forM headConstructors $ \(mPat, specializer) -> do
                case specializer of
                  PAT.LiteralSpecializer literal -> do
                    let occurrences' = V.tail occurrences
                    specialMatrix <- PATS.specialize h isNoetic cursor [] specializer mat
                    cont <- compilePatternMatrix' h consCaseVarsRef isNoetic occurrences' specialMatrix
                    return $ DT.LiteralCase mPat literal cont
                  PAT.ConsSpecializer consInfo@(PAT.ConsInfo {..}) -> do
                    let hGen = H.gensymHandle h
                    let createDataHoles = mapM (const $ WT.createTypeHole hGen mPat []) [1 .. Arity.reify dataArity]
                    dataHoles <- liftIO createDataHoles
                    dataTypeHoles <- liftIO createDataHoles
                    ConsCaseVars {consImpVars, consVars} <-
                      liftIO $ getConsCaseVars h consCaseVarsRef cursor consInfo
                    let consImpBinders = map (\x -> (mPat, VK.normal, x, mPat :< WT.Tau)) consImpVars
                    let typeArgs = dataHoles ++ map (\x -> mPat :< WT.TyVar x) consImpVars
                    let ms = map fst args
                    let consVars' = zip ms consVars
                    (consBinders', h') <- liftIO $ alignConsBinders h consVars'
                    let occurrences' = V.fromList consVars' <> V.tail occurrences
                    specialMatrix <- PATS.specialize h isNoetic cursor typeArgs specializer mat
                    specialDecisionTree <-
                      compilePatternMatrix' h' consCaseVarsRef isNoetic occurrences' specialMatrix
                    let dataArgs' = zip dataHoles dataTypeHoles
                    return $
                      DT.ConsCase $
                        DT.ConsCaseRecord
                          { mCons = mPat,
                            consDD = consDD,
                            isConstLike = isConstLike,
                            disc = disc,
                            dataArgs = dataArgs',
                            consImpBinders = consImpBinders,
                            consBinders = consBinders',
                            cont = specialDecisionTree
                          }
              fallbackClause <-
                if PAT.coversAllConstructors headConstructors
                  then return DT.Unreachable
                  else do
                    fallbackMatrix <- PATF.getFallbackMatrix h isNoetic cursor mat
                    compilePatternMatrix' h consCaseVarsRef isNoetic (V.tail occurrences) fallbackMatrix
              t <- liftIO $ WT.createTypeHole (H.gensymHandle h) mCursor []
              return $ DT.Switch (cursor, t) (fallbackClause, clauseList)

alignConsBinders ::
  H.Handle ->
  [(Hint, Ident)] ->
  IO ([BinderF WT.WeakType], H.Handle)
alignConsBinders h binder =
  case binder of
    [] -> do
      return ([], h)
    (mx, x) : xts -> do
      t <- WT.createTypeHole (H.gensymHandle h) mx []
      let h' = H.extendWithoutInsert h mx x
      (xts', h'') <- alignConsBinders h' xts
      return ((mx, VK.normal, x, t) : xts', h'')

asLetSeq ::
  H.Handle ->
  [(Maybe (Hint, VK.VarKind, Ident), WT.WeakTerm)] ->
  IO [(BinderF WT.WeakType, WT.WeakTerm)]
asLetSeq h binder =
  case binder of
    [] ->
      return []
    (Nothing, _) : xes -> do
      asLetSeq h xes
    (Just (m, k, from), to) : xes -> do
      hole <- liftIO $ WT.createTypeHole (H.gensymHandle h) m []
      cont' <- asLetSeq h xes
      return $ ((m, k, from, hole), to) : cont'

ensurePatternMatrixSanity :: H.Handle -> PAT.PatternMatrix a -> App ()
ensurePatternMatrixSanity h mat =
  case PAT.unconsRow mat of
    Nothing ->
      return ()
    Just (row, rest) -> do
      ensurePatternRowSanity h row
      ensurePatternMatrixSanity h rest

ensurePatternRowSanity :: H.Handle -> PAT.PatternRow a -> App ()
ensurePatternRowSanity h (patternVector, _) = do
  mapM_ (ensurePatternSanity h) $ V.toList patternVector

ensurePatternSanity :: H.Handle -> (Hint, PAT.Pattern) -> App ()
ensurePatternSanity h (m, pat) =
  case pat of
    PAT.Var k v -> do
      liftIO $ Tag.insertBinder (H.tagHandle h) (m, k, v, ())
    PAT.Literal _ -> do
      return ()
    PAT.WildcardVar {} ->
      return ()
    PAT.Cons consInfo -> do
      forM_ (catMaybes (PAT.impBinders consInfo)) $ \(mx, x) ->
        liftIO $ Tag.insertBinder (H.tagHandle h) (mx, VK.normal, x, ())
      let arity = length (PAT.args consInfo)
      when (arity /= Arity.reify (PAT.consArity consInfo)) $ do
        let consDD' = renderDD (H.modulePathMap h) $ PAT.consDD consInfo
        raiseError m $
          "The constructor `"
            <> consDD'
            <> "` expects "
            <> T.pack (show (Arity.reify (PAT.consArity consInfo)))
            <> " arguments, but found "
            <> T.pack (show arity)
            <> "."
      mapM_ (ensurePatternSanity h) (PAT.args consInfo)
