module Kernel.Elaborate.Inline
  ( new,
    inline,
    inlineType,
    withBinders,
  )
where

import App.App (App)
import App.Run (raiseCritical, raiseError)
import Control.Comonad.Cofree
import Control.Monad
import Control.Monad.IO.Class
import Data.Bitraversable (bimapM)
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.HashMap.Strict qualified as Map
import Data.HashSet qualified as HS
import Data.IORef
import Data.IntMap qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.List (find, partition, sortOn)
import Data.Map.Strict qualified as OrdMap
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Traversable (mapAccumM)
import Gensym.Gensym qualified as Gensym
import Kernel.Common.Handle.Global.Data qualified as Data
import Kernel.Common.Handle.Global.Def (DefInfo (..), DefKind (..))
import Kernel.Common.Handle.Global.ModulePath qualified as ModulePath
import Kernel.Common.Handle.Global.OptimizableData qualified as OptimizableData
import Kernel.Common.Handle.Global.TypeDef qualified as TypeDef
import Kernel.Common.Handle.Local.Tag qualified as Tag
import Kernel.Common.OptimizableData qualified as OD
import Kernel.Elaborate.Inline.ConstantFold qualified as ConstantFold
import Kernel.Elaborate.Inline.Env qualified as Env
import Kernel.Elaborate.Inline.Handle
import Kernel.Elaborate.Inline.Magic qualified as Magic
import Kernel.Elaborate.Trace.Render
import Language.Common.Arity qualified as Arity
import Language.Common.Attr.DataIntro qualified as AttrDI
import Language.Common.Attr.Lam qualified as AttrL
import Language.Common.Attr.VarGlobal qualified as AttrVG
import Language.Common.BaseLowType qualified as BLT
import Language.Common.Binder
import Language.Common.CallConv qualified as CC
import Language.Common.CodeVariant qualified as CV
import Language.Common.CreateSymbol qualified as Sym
import Language.Common.DataInfo qualified as DI
import Language.Common.DecisionTree qualified as DT
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.Discriminant qualified as D
import Language.Common.Ident
import Language.Common.Ident.Reify qualified as Ident
import Language.Common.IsDestinationPassing (IsDestinationPassing)
import Language.Common.Literal qualified as L
import Language.Common.LocalDefKind qualified as LDK
import Language.Common.LowMagic qualified as LM
import Language.Common.Magic qualified as M
import Language.Common.Opacity qualified as O
import Language.Common.PrimNumSize (IntSize (..))
import Language.Common.PrimNumSize.Wrap qualified as Wrap
import Language.Common.StmtKind qualified as SK
import Language.Common.VarKind qualified as VK
import Language.Term.Children (globalNames, termChildren)
import Language.Term.DataInfo qualified as DataInfo
import Language.Term.Definition qualified as TD
import Language.Term.Eq qualified as TermEq
import Language.Term.FreeVars qualified as TM
import Language.Term.FreeVarsWithHints (freeTermVarsWithHints)
import Language.Term.PrimValue qualified as PV
import Language.Term.Stmt qualified as Stmt
import Language.Term.Subst qualified as Subst
import Language.Term.Term qualified as TM
import Language.Term.Trace qualified as TermTrace
import Language.Term.TraceID
import Language.Term.TraceSites qualified as TraceSites
import Language.Term.TypeKey (makeClosedTypeKey, makeTypeKeys)
import Logger.Hint

new :: Env.Env -> Hint -> Bool -> IO Handle
new env rootHint traceEnabled = do
  let Env.Env {..} = env
  let substHandle = Subst.new gensymHandle
  let definitions = Definitions {dmap, declaredExpandedSet}
  currentStepRef <- liftIO $ newIORef 0
  macroCallStack <- liftIO $ newIORef []
  localTemplateMap <- liftIO $ newIORef Map.empty
  localDefMap <- liftIO $ newIORef IntMap.empty
  floatedLocalDefs <- liftIO $ newIORef []
  let currentStage = 0
  let isInsideBoundaryUnquote = False
  let activeTropeEntries = IntMap.empty
  let pendingTerms = IntMap.empty
  let pendingTypes = IntMap.empty
  let nextPendingSerial = 0
  let instantiation = Nothing
  usedPendingSerialRef <- liftIO $ newIORef maxBound
  emittedBinders <- liftIO $ newIORef IntSet.empty
  let localTypeEnv = IntMap.empty
  let localTypeAttrs = IntMap.empty
  let expandingDefaults = S.empty
  return $ Handle {..}

getActiveTropeEntryList :: Handle -> [Stmt.TropeEntry]
getActiveTropeEntryList h =
  IntMap.findWithDefault [] (currentStage h) (activeTropeEntries h)

withoutPending :: Handle -> Handle
withoutPending h =
  h {pendingTerms = IntMap.empty, pendingTypes = IntMap.empty, instantiation = Nothing}

instantiating :: Maybe TermTrace.Remapping -> Handle -> Handle
instantiating traceRemapping h =
  (withoutPending h) {instantiation = Just (Instantiation {traceRemapping})}

remapTraceSite :: Handle -> TM.Term -> TM.Term
remapTraceSite h term@(m :< node) =
  case instantiation h of
    Just (Instantiation {traceRemapping = Just remapping})
      | traceID <- TraceSites.traceIDOf node,
        traceID /= noTrace ->
          m :< TraceSites.setTraceID (TermTrace.remapOrKeep remapping traceID) node
    _ ->
      term

withoutPendingTerms :: [Ident] -> Handle -> Handle
withoutPendingTerms xs h =
  h {pendingTerms = foldr (IntMap.delete . Ident.toInt) (pendingTerms h) xs}

withoutPendingTypes :: [Ident] -> Handle -> Handle
withoutPendingTypes xs h =
  h {pendingTypes = foldr (IntMap.delete . Ident.toInt) (pendingTypes h) xs}

withNormalized :: [(Ident, Normal)] -> Handle -> Handle
withNormalized xes =
  withPendingTerms [(Ident.toInt x, Normalized e) | (x, e) <- xes]

data ParameterSource
  = GivenArgument Normal
  | DefaultValue TM.Term

makeParameters ::
  [BinderF TM.Type] ->
  [BinderF TM.Type] ->
  [(BinderF TM.Type, TM.Term)] ->
  [TM.Type] ->
  [Normal] ->
  [Maybe TM.Term] ->
  (Subst.TypeSubst, [(BinderF TM.Type, ParameterSource)])
makeParameters impParams expParams defaultParams impArgs expArgs defaultArgs = do
  let subType = Subst.makeTypeSubst (map getBinderIdent impParams) impArgs
  let givenParams = zip expParams (map GivenArgument expArgs)
  (subType, givenParams ++ zipWith toDefaultParameter defaultParams defaultArgs)

toDefaultParameter :: (BinderF TM.Type, TM.Term) -> Maybe TM.Term -> (BinderF TM.Type, ParameterSource)
toDefaultParameter (binder, defaultValue) override =
  case override of
    Just e ->
      (binder, GivenArgument (asNormal e))
    Nothing ->
      (binder, DefaultValue defaultValue)

isTakenFromDefinition :: (a, ParameterSource) -> Bool
isTakenFromDefinition (_, source) =
  case source of
    GivenArgument _ ->
      False
    DefaultValue _ ->
      True

withTypeValues :: [(Ident, TM.Type)] -> Handle -> Handle
withTypeValues xts =
  withPendingTypes [(Ident.toInt x, Subst.TypeValue t) | (x, t) <- xts]

withTypeSubst :: Subst.TypeSubst -> Handle -> Handle
withTypeSubst sub =
  withPendingTypes (IntMap.toList sub)

enterBinder :: Handle -> BinderF TM.Type -> App (BinderF TM.Type, Handle)
enterBinder h (m, k, x, t) = do
  renaming <- liftIO $ getBinderRenaming h x
  case renaming of
    Just x' ->
      return $ recordBinder (m, k, x', t) $ withPendingTerms [(Ident.toInt x, RenamedTerm x')] h
    Nothing ->
      return $ recordBinder (m, k, x, t) $ withoutPendingTerms [x] h

enterTypeBinder :: Handle -> BinderF TM.Type -> App (BinderF TM.Type, Handle)
enterTypeBinder h (m, k, x, t) = do
  renaming <- liftIO $ getBinderRenaming h x
  case renaming of
    Just x' ->
      return $ recordBinder (m, k, x', t) $ withPendingTypes [(Ident.toInt x, Subst.TypeRenaming x')] h
    Nothing ->
      return $ recordBinder (m, k, x, t) $ withoutPendingTypes [x] h

enterCursor :: Handle -> BinderF TM.Type -> App (BinderF TM.Type, Handle)
enterCursor h binder = do
  (cursorBinder, h') <- enterBinder h binder
  let cursorEntry = (Ident.toInt $ getBinderIdent binder, Cursor $ getBinderIdent cursorBinder)
  return (cursorBinder, withPendingTerms [cursorEntry] h')

recordBinder :: BinderF TM.Type -> Handle -> (BinderF TM.Type, Handle)
recordBinder binder h =
  (binder, withBinders [binder] h)

getBinderRenaming :: Handle -> Ident -> IO (Maybe Ident)
getBinderRenaming h x = do
  emitted <- readIORef (emittedBinders h)
  if isJust (instantiation h) || IntSet.member (Ident.toInt x) emitted
    then do
      x' <- Sym.newIdentFromIdent (gensymHandle h) x
      modifyIORef' (emittedBinders h) (IntSet.insert (Ident.toInt x'))
      return $ Just x'
    else do
      modifyIORef' (emittedBinders h) (IntSet.insert (Ident.toInt x))
      return Nothing

enterCursors :: Handle -> [BinderF TM.Type] -> App ([BinderF TM.Type], Handle)
enterCursors h binders =
  case binders of
    [] ->
      return ([], h)
    binder : rest -> do
      (binder', h') <- enterCursor h binder
      (rest', h'') <- enterCursors h' rest
      return (binder' : rest', h'')

withPendingTerms :: [(Int, PendingTerm)] -> Handle -> Handle
withPendingTerms entries h = do
  let start = nextPendingSerial h
  h
    { pendingTerms = insertPendingEntries start entries (pendingTerms h),
      nextPendingSerial = start + length entries
    }

withPendingTypes :: [(Int, Subst.TypeEntry)] -> Handle -> Handle
withPendingTypes entries h = do
  let start = nextPendingSerial h
  h
    { pendingTypes = insertPendingEntries start entries (pendingTypes h),
      nextPendingSerial = start + length entries
    }

insertPendingEntries :: Int -> [(Int, a)] -> IntMap.IntMap (Pending a) -> IntMap.IntMap (Pending a)
insertPendingEntries start entries table =
  foldr (\(serial, (x, e)) -> IntMap.insert x (Pending serial e)) table (zip [start ..] entries)

lookupPendingTerm :: Handle -> Hint -> Ident -> App (Maybe Normal)
lookupPendingTerm h m x =
  case IntMap.lookup (Ident.toInt x) (pendingTerms h) of
    Nothing ->
      return Nothing
    Just (Pending {pendingSerial, pendingEntry}) -> do
      liftIO $ recordPendingUse h pendingSerial
      case pendingEntry of
        Normalized e ->
          return $ Just e
        RenamedTerm x' ->
          return $ Just $ asValue $ m :< TM.Var x'
        Cursor x' ->
          return $ Just $ Normal (m :< TM.Var x') False

lookupPendingType :: Handle -> Hint -> Ident -> IO (Maybe TM.Type)
lookupPendingType h m x =
  case IntMap.lookup (Ident.toInt x) (pendingTypes h) of
    Nothing ->
      return Nothing
    Just (Pending {pendingSerial, pendingEntry}) -> do
      recordPendingUse h pendingSerial
      case pendingEntry of
        Subst.TypeValue t ->
          return $ Just t
        Subst.TypeRenaming x' ->
          return $ Just $ m :< TM.TyVar x'

toTermSubstEntry :: PendingTerm -> Subst.TermEntry
toTermSubstEntry entry =
  case entry of
    Normalized e ->
      Subst.TermValue (normalTerm e)
    RenamedTerm x' ->
      Subst.TermRenaming x'
    Cursor x' ->
      Subst.TermRenaming x'

resolveLeafVar :: Handle -> Ident -> IO [Ident]
resolveLeafVar h x =
  case IntMap.lookup (Ident.toInt x) (pendingTerms h) of
    Nothing ->
      return [x]
    Just (Pending {pendingSerial, pendingEntry}) -> do
      recordPendingUse h pendingSerial
      case pendingEntry of
        RenamedTerm x' ->
          return [x']
        Cursor x' ->
          return [x']
        Normalized {} ->
          return []

resolveCursorVar :: Handle -> Ident -> IO Ident
resolveCursorVar h x =
  fromMaybe x . listToMaybe <$> resolveLeafVar h x

recordPendingUse :: Handle -> Int -> IO ()
recordPendingUse h serial =
  modifyIORef' (usedPendingSerialRef h) (min serial)

trackAlteration :: Handle -> App a -> App (a, Bool)
trackAlteration h action = do
  let ref = usedPendingSerialRef h
  outer <- liftIO $ readIORef ref
  liftIO $ writeIORef ref maxBound
  result <- action
  inner <- liftIO $ readIORef ref
  liftIO $ writeIORef ref (min outer inner)
  return (result, inner < nextPendingSerial h || isJust (instantiation h))

toPendingSubst :: Handle -> Subst.Subst
toPendingSubst h = do
  Subst.Subst
    { Subst.termSubst = IntMap.map (toTermSubstEntry . pendingEntry) (pendingTerms h),
      Subst.typeSubst = IntMap.map pendingEntry (pendingTypes h)
    }

applyPending :: Handle -> TM.Term -> IO TM.Term
applyPending h e =
  case instantiation h of
    Just (Instantiation {traceRemapping}) ->
      Subst.substAndRefresh (substHandle h) traceRemapping (toPendingSubst h) e
    Nothing ->
      substitutePendingValues h e

substitutePendingValues :: Handle -> TM.Term -> IO TM.Term
substitutePendingValues h e = do
  if IntMap.null (pendingTerms h) && IntMap.null (pendingTypes h)
    then return e
    else do
      result <- Subst.substIfChanged (substHandle h) (toPendingSubst h) e
      case result of
        Nothing ->
          return e
        Just e' -> do
          let free = IntSet.fromList $ map Ident.toInt $ S.toList $ TM.freeVars e
          let usedTerms = IntMap.elems $ IntMap.restrictKeys (pendingTerms h) free
          let usedTypes = IntMap.elems $ IntMap.restrictKeys (pendingTypes h) free
          let used = map pendingSerial usedTerms ++ map pendingSerial usedTypes
          let allSerials =
                map pendingSerial (IntMap.elems (pendingTerms h))
                  ++ map pendingSerial (IntMap.elems (pendingTypes h))
          let candidates = if null used then allSerials else used
          recordPendingUse h $ minimum candidates
          return e'

inline :: Handle -> TM.Term -> App TM.Term
inline h e = do
  liftIO $ recordLocalBinders h
  inline' h e

recordLocalBinders :: Handle -> IO ()
recordLocalBinders h =
  modifyIORef' (emittedBinders h) (IntSet.union (IntMap.keysSet (localTypeEnv h)))

asNormal :: TM.Term -> Normal
asNormal e =
  Normal e (TM.isValue e)

asValue :: TM.Term -> Normal
asValue e =
  Normal e True

inlineType :: Handle -> TM.Type -> App TM.Type
inlineType h t = do
  liftIO $ recordLocalBinders h
  inlineType' h t

incrementStep :: Handle -> IO ()
incrementStep h =
  chargeSteps h 1

chargeSteps :: Handle -> Int -> IO ()
chargeSteps h cost = do
  let Handle {currentStepRef} = h
  modifyIORef' currentStepRef (+ cost)

enterInstanceBody :: Handle -> Handle
enterInstanceBody h =
  withoutPending $
    h
      { currentStage = 0,
        activeTropeEntries = IntMap.singleton 0 (getActiveTropeEntryList h),
        traceEnabled = False
      }

detectPossibleInfiniteLoop :: Handle -> App ()
detectPossibleInfiniteLoop h = do
  let Handle {reductionLimit, currentStepRef, rootHint} = h
  currentStep <- liftIO $ readIORef currentStepRef
  when (reductionLimit < currentStep) $ do
    raiseError rootHint $ "Exceeded the reduction limit of " <> T.pack (show reductionLimit)

inline' :: Handle -> TM.Term -> App TM.Term
inline' h e =
  normalTerm <$> bindFloatedLocalDefs h (inlineNormal h e)

bindFloatedLocalDefs :: Handle -> App Normal -> App Normal
bindFloatedLocalDefs h action = do
  outerDefs <- liftIO $ readIORef (floatedLocalDefs h)
  liftIO $ writeIORef (floatedLocalDefs h) []
  normal <- action
  innerDefs <- liftIO $ readIORef (floatedLocalDefs h)
  liftIO $ writeIORef (floatedLocalDefs h) outerDefs
  return $ bindUsedLocalDefs (reverse innerDefs) normal

data CompileTimeMagicUse = CompileTimeMagicUse
  { useStage :: Int,
    usePath :: [(DD.DefiniteDescription, Hint, TraceID)],
    useSite :: (Hint, TraceID),
    useMagicName :: T.Text
  }

ensureNoCompileTimeMagic :: Handle -> Hint -> TM.Term -> App ()
ensureNoCompileTimeMagic h spliceHint e = do
  visitedRef <- liftIO $ newIORef HS.empty
  found <- liftIO $ findCompileTimeMagic h visitedRef (currentStage h) noTrace e
  forM_ found $ reportCompileTimeMagicUse h spliceHint

findCompileTimeMagic ::
  Handle ->
  IORef (HS.HashSet DD.DefiniteDescription) ->
  Int ->
  TraceID ->
  TM.Term ->
  IO (Maybe CompileTimeMagicUse)
findCompileTimeMagic h visitedRef stage enclosingTraceID term@(_ :< termNode) = do
  let nodeTraceID = TraceSites.traceIDOf termNode
  let traceID = if nodeTraceID /= noTrace then nodeTraceID else enclosingTraceID
  case term of
    m :< TM.Magic _ magic
      | not (isCompileStage stage),
        Just magicName <- M.getCompileTimeName magic ->
          return $ Just $ CompileTimeMagicUse stage [] (m, traceID) magicName
    m :< TM.VarGlobal _ dd
      | not (isCompileStage stage),
        Just defInfo <- Map.lookup dd (dmap (definitions h)),
        defKind defInfo == DefineMeta -> do
          visited <- readIORef visitedRef
          if HS.member dd visited
            then return Nothing
            else do
              modifyIORef' visitedRef $ HS.insert dd
              let bodies = map snd (defDefaultParams defInfo) ++ [defBody defInfo]
              found <- findFirstM (findCompileTimeMagic h visitedRef 0 noTrace) bodies
              return $ fmap (\use -> use {usePath = (dd, m, traceID) : usePath use}) found
    _ :< TM.CodeIntro codeVariant body ->
      findCompileTimeMagic h visitedRef (stage - CV.getStageOffset codeVariant) traceID body
    _ :< TM.CodeElim _ body ->
      findCompileTimeMagic h visitedRef (stage + 1) traceID body
    _ :< node ->
      findFirstM (findCompileTimeMagic h visitedRef stage traceID) (termChildren node)

findFirstM :: (a -> IO (Maybe b)) -> [a] -> IO (Maybe b)
findFirstM f xs =
  case xs of
    [] ->
      return Nothing
    x : rest -> do
      result <- f x
      case result of
        Just _ ->
          return result
        Nothing ->
          findFirstM f rest

reportCompileTimeMagicUse :: Handle -> Hint -> CompileTimeMagicUse -> App a
reportCompileTimeMagicUse h spliceHint use = do
  let CompileTimeMagicUse {useStage, usePath, useSite, useMagicName} = use
  let siteTraceID =
        case usePath of
          (_, _, traceID) : _ ->
            traceID
          [] ->
            snd useSite
  siteFrames <- liftIO $ getSpliceSiteFrames h spliceHint siteTraceID
  pathFrames <- liftIO $ forM usePath $ \(dd, m, traceID) -> do
    hint <- getSourceHint h m traceID
    return $ calleeFrameInfo hint TermTrace.DefineMetaFrame dd
  useHint <- liftIO $ uncurry (getSourceHint h) useSite
  let frames = siteFrames ++ pathFrames
  traceBlock <- liftIO $ renderTrace h frames useHint $ "Found `magic " <> useMagicName <> "`"
  raiseError (maybe useHint frameInfoHint (listToMaybe frames)) $
    "`magic "
      <> useMagicName
      <> "` is only allowed at stage >= 1, but found stage "
      <> T.pack (show useStage)
      <> ":\n\n"
      <> traceBlock

raiseBlockedCode :: Handle -> Hint -> TM.Term -> App a
raiseBlockedCode h m e =
  case TraceSites.findBlocker e of
    Just blocker -> do
      let blockerTraceID = TraceSites.blockerTraceID blocker
      frames <- liftIO $ getSpliceSiteFrames h m blockerTraceID
      site <- liftIO $ getSourceHint h (TraceSites.blockerHint blocker) blockerTraceID
      traceBlock <- liftIO $ renderTrace h frames site (TraceSites.describeTraceBlocker blocker)
      raiseError m $
        "Expected code at compile time, but got "
          <> TraceSites.describeBlocker blocker
          <> ":\n\n"
          <> traceBlock
    Nothing ->
      raiseError m "Expected code at compile time, but got a term that is not a value"

getSourceHint :: Handle -> Hint -> TraceID -> IO Hint
getSourceHint h m traceID =
  if not (null (hintFilePath m))
    then return m
    else fromMaybe m . snd <$> resolveTrace (traceHandle h) traceID

getSpliceSiteFrames :: Handle -> Hint -> TraceID -> IO [FrameInfo]
getSpliceSiteFrames h spliceHint traceID = do
  expansions <- readIORef (macroCallStack h)
  let expansionFrames = map toExpansionFrame $ reverse expansions
  traceFrames <- fst <$> resolveTrace (traceHandle h) traceID
  case (traceFrames, getTraceOwner h traceID) of
    ([], Just (owner, ownerKind))
      | fmap (\(dd, _, _) -> dd) (listToMaybe expansions) /= Just owner ->
          return $ expansionFrames ++ [toExpansionFrame (owner, ownerKind, spliceHint)]
    _ ->
      return $ expansionFrames ++ traceFrames

toExpansionFrame :: (DD.DefiniteDescription, DefKind, Hint) -> FrameInfo
toExpansionFrame (dd, defKind, hint) =
  calleeFrameInfo hint (toFrameKind defKind) dd

getTraceOwner :: Handle -> TraceID -> Maybe (DD.DefiniteDescription, DefKind)
getTraceOwner h (TraceID rawID) =
  fmap (fmap defKind) $ listToMaybe $ Map.toList $ Map.filter (IntSet.member rawID . traceSiteIDs) (dmap (definitions h))

inlineNormal :: Handle -> TM.Term -> App Normal
inlineNormal h term = do
  detectPossibleInfiniteLoop h
  let rawTerm = remapTraceSite h term
  case rawTerm of
    m :< TM.Var x ->
      fromMaybe (asValue rawTerm) <$> lookupPendingTerm h m x
    m :< TM.VarGlobal attr dd
      | not (isCompileStage (currentStage h)),
        not (isInsideBoundaryUnquote h),
        Just defInfo <- Map.lookup dd (dmap (definitions h)),
        defKind defInfo == DefineMeta -> do
          instanceName <- findOrCreateRunTimeInstance h m dd defInfo
          return $ asValue $ m :< TM.VarGlobal attr instanceName
      | not (isInsideBoundaryUnquote h),
        HS.member dd (declaredExpandedSet (definitions h)),
        not (Map.member dd (dmap (definitions h))) ->
          raiseUseBeforeDefinition h m dd
      | otherwise ->
          return $ asValue rawTerm
    m :< TM.PiIntro attr impParams expParams defaultParams e -> do
      ((attr', impParams', expParams', defaultParams', e'), isAltered) <- trackAlteration h $ do
        (impParams', hImp) <- inlineTypeParams h impParams
        (expParams', hExp) <- inlineTermBinders hImp expParams
        attr' <- traverse (inlineType' hExp) attr
        (defaultParams', hBody) <- inlineLetSeq hExp defaultParams
        e' <- if isCompileStage (currentStage h) then liftIO (applyPending hBody e) else inline' hBody e
        return (attr', impParams', expParams', defaultParams', e')
      identity <-
        if isAltered
          then liftIO $ Gensym.newCount (gensymHandle h)
          else return $ AttrL.identity attr
      return $ asValue $ m :< TM.PiIntro (attr' {AttrL.identity = identity}) impParams' expParams' defaultParams' e'
    m :< TM.PiElim callTraceID conv e impArgs expArgs defaultArgs -> do
      conv' <- CC.traverseTypes (inlineType' h) conv
      e' <- inlineNormal h e
      impArgs' <- mapM (inlineType' h) impArgs
      expArgsNormal <- mapM (inlineNormal h) expArgs
      defaultArgs' <- mapM (traverse (fmap normalTerm . inlineNormal h)) defaultArgs
      inlineApplication h m callTraceID conv' (normalTerm e') impArgs' expArgsNormal defaultArgs'
    m :< TM.DataIntro attr consName dataArgs consImpArgs consArgs -> do
      dataArgs' <- mapM (inlineType' h) dataArgs
      consImpArgs' <- mapM (inlineType' h) consImpArgs
      consArgs' <- mapM (inlineNormal h) consArgs
      let e' = m :< TM.DataIntro attr consName dataArgs' consImpArgs' (map normalTerm consArgs')
      return $ Normal e' (all isNormalValue consArgs')
    m :< TM.DataElim traceID isNoetic oets decisionTree -> do
      let (os, es, ts) = unzip3 oets
      es' <- mapM (inlineNormal h) es
      ts' <- mapM (inlineType' h) ts
      reduceDataElim h m traceID isNoetic (zip3 os es' ts') decisionTree
    m :< TM.BoxIntro traceID letSeq e -> do
      (letSeq', hLet) <- inlineLetSeq h letSeq
      e' <- inline' hLet e
      registerResidual h $ m :< TM.BoxIntro traceID letSeq' e'
    m :< TM.BoxIntroLift t e -> do
      t' <- inlineType' h t
      e' <- inlineNormal h e
      return $ Normal (m :< TM.BoxIntroLift t' (normalTerm e')) (isNormalValue e')
    m :< TM.EmbedIntro e -> do
      e' <- inlineNormal h e
      return $ asValue $ m :< TM.EmbedIntro (normalTerm e')
    m :< TM.BoxElim traceID castSeq mxt e1 uncastSeq e2 -> do
      (castSeq', hCast) <- inlineLetSeq h castSeq
      (mxtInlined, e1') <- bimapM (inlineTypeBinder hCast) (inline' hCast) (mxt, e1)
      (mxt', hCont) <- enterBinder hCast mxtInlined
      (uncastSeq', hUncast) <- inlineLetSeq hCont uncastSeq
      e2' <- inline' hUncast e2
      registerResidual h $ m :< TM.BoxElim traceID castSeq' mxt' e1' uncastSeq' e2'
    m :< TM.CodeIntro codeVariant e -> do
      let hInner = h {currentStage = currentStage h - CV.getStageOffset codeVariant}
      e' <- inline' hInner e
      e'' <-
        case codeVariant of
          CV.CodeVariantK ->
            return e'
          CV.CodeVariantC ->
            liftIO $ bindReferencedLocalDefs h e'
      return $ asValue $ m :< TM.CodeIntro codeVariant e''
    m :< TM.CodeElim traceID e -> do
      let innerStage = currentStage h + 1
      let crossesBoundary = not (isInsideBoundaryUnquote h) && isCompileStage innerStage
      let isInside = isInsideBoundaryUnquote h || crossesBoundary
      let hInner = h {currentStage = innerStage, isInsideBoundaryUnquote = isInside}
      e' <- inline' hInner e
      case e' of
        _ :< TM.CodeIntro codeVariant e'' -> do
          liftIO $ incrementStep h
          when (codeVariant == CV.CodeVariantC && not (isCompileStage (currentStage h))) $
            ensureNoCompileTimeMagic h m e''
          if crossesBoundary
            then inlineNormal (withoutPending h) e''
            else return $ asNormal e''
        _
          | crossesBoundary ->
              raiseBlockedCode h m e'
          | otherwise ->
              registerResidual h $ m :< TM.CodeElim traceID e'
    m :< TM.TauIntro ty -> do
      ty' <- inlineType' h ty
      return $ asValue $ m :< TM.TauIntro ty'
    m :< TM.TauElim traceID (mx, k, x) e1 e2 -> do
      e1' <- inlineNormal h e1
      case normalTerm e1' of
        _ :< TM.TauIntro ty -> do
          expand (withTypeValues [(x, ty)] h) e2
        e1'' -> do
          ((_, _, x', _), hBody) <- enterTypeBinder h (mx, k, x, mx :< TM.Tau)
          e2' <- inline' hBody e2
          registerResidual h $ m :< TM.TauElim traceID (mx, k, x') e1'' e2'
    m :< TM.Let mxt@(_, _, x, _) e1 e2 -> do
      e1' <- inlineNormal h e1
      if isNormalValue e1' && not (isInsideBoundaryQuote h)
        then expand (withNormalized [(x, e1')] h) e2
        else do
          (mxt', hBody) <- inlineTypeBinder h mxt >>= enterBinder h
          e2' <- inline' hBody e2
          return $ asNormal $ m :< TM.Let mxt' (normalTerm e1') e2'
    m :< TM.LetRec kind attr mxt impParams expParams defaultParams e cont -> do
      hCont <- inlineLocalDef h m kind attr mxt impParams expParams defaultParams e
      inlineNormal hCont cont
    m :< TM.Invoke tropeNames body
      | isInsideBoundaryUnquote h -> do
          body' <- inline' h body
          registerResidual h $ m :< TM.Invoke tropeNames body'
      | otherwise -> do
          tropeEntryList <- activateTropes h m tropeNames
          let tropeEntryList' = tropeEntryList ++ getActiveTropeEntryList h
          inlineNormal (h {activeTropeEntries = IntMap.insert (currentStage h) tropeEntryList' (activeTropeEntries h)}) body
    m :< TM.Prim prim -> do
      prim' <- traverse (inlineType' (withoutPending h)) prim
      return $ asValue $ m :< TM.Prim prim'
    m :< TM.Magic traceID magic -> do
      case magic of
        M.LowMagic lowMagic -> do
          case lowMagic of
            LM.Cast _ _ e ->
              inlineNormal h e
            _ -> do
              lowMagic' <- inlineLowMagic h lowMagic
              registerResidual h (m :< TM.Magic traceID (M.LowMagic lowMagic'))
        M.Calloc sizeType num size -> do
          sizeType' <- inlineType' h sizeType
          num' <- inline' h num
          size' <- inline' h size
          registerResidual h (m :< TM.Magic traceID (M.Calloc sizeType' num' size'))
        M.Malloc sizeType size -> do
          sizeType' <- inlineType' h sizeType
          size' <- inline' h size
          registerResidual h (m :< TM.Magic traceID (M.Malloc sizeType' size'))
        M.MallocOpaque sizeType size -> do
          sizeType' <- inlineType' h sizeType
          size' <- inline' h size
          registerResidual h (m :< TM.Magic traceID (M.MallocOpaque sizeType' size'))
        M.Realloc sizeType ptr size -> do
          sizeType' <- inlineType' h sizeType
          ptr' <- inline' h ptr
          size' <- inline' h size
          registerResidual h (m :< TM.Magic traceID (M.Realloc sizeType' ptr' size'))
        M.Free unitType ptr -> do
          unitType' <- inlineType' h unitType
          ptr' <- inline' h ptr
          registerResidual h (m :< TM.Magic traceID (M.Free unitType' ptr'))
        M.InspectType mid _ typeExpr -> do
          typeExpr' <- inlineType' h typeExpr
          Magic.evaluateInspectType h m mid typeExpr' >>= expand (withoutPending h)
        M.EqType moduleID typeExpr1 typeExpr2 -> do
          typeExpr1' <- inlineType' h typeExpr1
          typeExpr2' <- inlineType' h typeExpr2
          asNormal <$> Magic.evaluateEqType m moduleID typeExpr1' typeExpr2'
        M.ShowType typeExpr -> do
          typeExpr' <- inlineType' h typeExpr
          asNormal <$> Magic.evaluateShowType m typeExpr'
        M.TextCons rune text -> do
          rune' <- inline' h rune
          text' <- inline' h text
          asNormal <$> Magic.evaluateTextCons h m rune' text'
        M.TextUncons mid text -> do
          text' <- inline' h text
          Magic.evaluateTextUncons h m mid text' >>= expand (withoutPending h)
        M.MakeSwitch mid key fallback clauses -> do
          key' <- inline' h key
          fallback' <- inline' h fallback
          clauses' <- inline' h clauses
          Magic.evaluateMakeSwitch h m mid key' fallback' clauses' >>= expand (withoutPending h)
        M.FreeVariables mid code -> do
          code' <- inline' h code
          Magic.evaluateFreeVariables h (inlineType' (withoutPending h)) m mid code' >>= expand (withoutPending h)
        M.CompileError msg -> do
          msg' <- inline' h msg
          asNormal <$> Magic.evaluateCompileError h m msg'
        M.GetOriginFileName -> do
          asNormal <$> Magic.evaluateGetOriginFileName h m
        M.GetOriginLine -> do
          asNormal <$> Magic.evaluateGetOriginLine h m
        M.GetOriginColumn -> do
          asNormal <$> Magic.evaluateGetOriginColumn h m

inlineApplication ::
  Handle ->
  Hint ->
  TraceID ->
  CC.CallConv TM.Type ->
  TM.Term ->
  [TM.Type] ->
  [Normal] ->
  [Maybe TM.Term] ->
  App Normal
inlineApplication h m callTraceID conv' e' impArgs' expArgsNormal defaultArgs' = do
  let expArgs' = map normalTerm expArgsNormal
  let Handle {definitions = Definitions {dmap, declaredExpandedSet}} = h
  localTemplates <- liftIO $ readIORef (localTemplateMap h)
  localDefs <- liftIO $ readIORef (localDefMap h)
  let residual = m :< TM.PiElim callTraceID conv' e' impArgs' expArgs' defaultArgs'
  let instantiate mUse = instantiateTemplate h m mUse callTraceID conv' impArgs' expArgsNormal defaultArgs'
  let lookupTemplate dd = do
        case Map.lookup dd dmap of
          Just defInfo
            | defKind defInfo == Template ->
                Just $ templateFromDefInfo dd defInfo
          _ ->
            Map.lookup dd localTemplates
  let reduceApplication owner mDefaultCallee impParams expParams defaultParams canReduce reduce =
        if length impParams /= length impArgs'
          || length expParams /= length expArgs'
          || length defaultParams /= length defaultArgs'
          then registerResidual h residual
          else do
            let (subType, params) = makeParameters impParams expParams defaultParams impArgs' expArgsNormal defaultArgs'
            let defaultFrameCtx = (\dd -> (dd, m, callTraceID)) <$> mDefaultCallee
            if CC.isNoetic conv' || isInsideBoundaryQuote h || not canReduce
              then
                if not (any isTakenFromDefinition params)
                  then registerResidual h residual
                  else do
                    expandDefaultArgs h owner subType defaultFrameCtx params expArgs' defaultArgs' $ \expArgs'' defaultArgs'' ->
                      registerResidual h $ m :< TM.PiElim callTraceID conv' e' impArgs' expArgs'' defaultArgs''
              else do
                liftIO $ chargeSteps h (sum (map TM.getTypeSize impArgs'))
                detectPossibleInfiniteLoop h
                reduce subType defaultFrameCtx params
  let expandLambda body subType _ params = do
        let paramIds = map (\((_, _, x, _), _) -> x) params
        bindParameters h subType Nothing params $ \values letBinders -> do
          let hExpansion =
                withBinders letBinders $
                  withNormalized (zip paramIds values) $
                    withTypeSubst subType $
                      withoutPending h
          expand hExpansion body
  case e' of
    (_ :< TM.PiIntro (AttrL.Attr {identity}) impParams expParams defaultParams body) ->
      reduceApplication (LocalOwner identity) Nothing impParams expParams defaultParams True (expandLambda body)
    (_ :< TM.Var x)
      | Just localDef <- IntMap.lookup (Ident.toInt x) localDefs -> do
          let LocalDef {localDefKind, localDefAttr, localDefImpParams, localDefExpParams, localDefDefaultParams, localDefBody} = localDef
          case localDefKind of
            LDK.Template ->
              if isInsideBoundaryUnquote h
                then registerResidual h residual
                else do
                  template <- registerLocalTemplate h m localDef
                  instantiate m template
            _ -> do
              let canReduce = canReduceLocalDefKind h localDefKind
              let owner = LocalOwner (AttrL.identity localDefAttr)
              reduceApplication owner Nothing localDefImpParams localDefExpParams localDefDefaultParams canReduce (expandLambda localDefBody)
    (mUse :< TM.VarGlobal _ dd)
      | Just template <- lookupTemplate dd ->
          if isInsideBoundaryUnquote h
            then registerResidual h residual
            else instantiate mUse template
      | Just defInfo <- Map.lookup dd dmap -> do
          let DefInfo {defImpParams, defExpParams, defDefaultParams, defBody, defKind, traceSiteIDs} = defInfo
          let canReduce = canInlineDefKind h defKind
          reduceApplication (GlobalOwner dd) (Just dd) defImpParams defExpParams defDefaultParams canReduce $ \subType defaultFrameCtx params -> do
            let tracer = if defKind == DefineMeta then withMacroHint h dd defKind m else id
            remapTrace <- prepareTraceRemapping h dd (toFrameKind defKind) traceSiteIDs m callTraceID
            let hBody = instantiating remapTrace h
            let paramIds = map (\((_, _, x, _), _) -> x) params
            tracer $ bindParameters h subType defaultFrameCtx params $ \values letBinders -> do
              let hExpansion =
                    withBinders letBinders $
                      withNormalized (zip paramIds values) $
                        withTypeSubst subType hBody
              expand hExpansion defBody
    (_ :< TM.Prim (PV.Op op))
      | CC.isNormal conv' -> do
          case ConstantFold.evaluatePrimOp m op expArgs' of
            Just result -> do
              return $ asNormal result
            Nothing ->
              registerResidual h residual
    (mUse :< TM.VarGlobal _ dd)
      | HS.member dd declaredExpandedSet ->
          raiseUseBeforeDefinition h mUse dd
    _ ->
      registerResidual h residual

bindUsedLocalDefs :: [LocalDef] -> Normal -> Normal
bindUsedLocalDefs localDefs normal =
  fst $ foldr bindUsedLocalDef (normal, TM.freeVars (normalTerm normal)) localDefs

bindUsedLocalDef :: LocalDef -> (Normal, S.Set Ident) -> (Normal, S.Set Ident)
bindUsedLocalDef localDef (normal, usedVars) = do
  let x = getBinderIdent (localDefBinder localDef)
  if S.member x usedVars
    then (asNormal $ bindLocalDef localDef (normalTerm normal), S.union usedVars (getLocalDefVars localDef))
    else (normal, usedVars)

getLocalDefVars :: LocalDef -> S.Set Ident
getLocalDefVars localDef = do
  let LocalDef {localDefBinder, localDefImpParams, localDefExpParams, localDefDefaultParams, localDefBody} = localDef
  TM.freeVarsLocalDef localDefBinder localDefImpParams localDefExpParams localDefDefaultParams localDefBody

bindLocalDef :: LocalDef -> TM.Term -> TM.Term
bindLocalDef localDef cont = do
  let LocalDef {..} = localDef
  localDefHint :< TM.LetRec localDefKind localDefAttr localDefBinder localDefImpParams localDefExpParams localDefDefaultParams localDefBody cont

inlineLocalDef ::
  Handle ->
  Hint ->
  LDK.LocalDefKind ->
  AttrL.Attr TM.Type ->
  BinderF TM.Type ->
  [BinderF TM.Type] ->
  [BinderF TM.Type] ->
  [(BinderF TM.Type, TM.Term)] ->
  TM.Term ->
  App Handle
inlineLocalDef h m kind attr mxt impParams expParams defaultParams e = do
  identity <- liftIO $ Gensym.newCount (gensymHandle h)
  (mxt', hSelf) <- inlineTypeBinder h mxt >>= enterBinder h
  let deferValue h' value = liftIO $ applyPending h' value
  let inlineDefault = if kind == LDK.Template then deferValue else inline'
  let inlineBody = if kind == LDK.Template || isCompileStage (currentStage h) then deferValue else inline'
  (impParams', hImp) <- inlineTypeParams hSelf impParams
  (expParams', hExp) <- inlineTermBinders hImp expParams
  attr' <- traverse (inlineType' hExp) attr
  (defaultParams', hBody) <- inlineLetSeqWith inlineDefault hExp defaultParams
  e' <- inlineBody hBody e
  let localDef = LocalDef m kind (attr' {AttrL.identity = identity}) mxt' impParams' expParams' defaultParams' e'
  liftIO $ modifyIORef' (localDefMap h) $ IntMap.insert (Ident.toInt (getBinderIdent mxt')) localDef
  liftIO $ modifyIORef' (floatedLocalDefs h) (localDef :)
  return hSelf

type Scrutinee =
  (Ident, Normal, TM.Type)

data OpenedScrutinee = OpenedScrutinee
  { openedValue :: Normal,
    constructor :: [Normal] -> Normal,
    arguments :: [Ident]
  }

data Scrutinees = Scrutinees
  { closedScrutinees :: [Scrutinee],
    openedScrutinees :: [(Ident, OpenedScrutinee)],
    cursorAliases :: IntMap.IntMap (Ident, Ident),
    openedTypes :: [(Ident, TM.Type)]
  }

data KnownValue
  = KnownData D.Discriminant [TM.Type] [Normal] ([Normal] -> Normal)
  | KnownLiteral IntSize L.Literal

reduceDataElim ::
  Handle ->
  Hint ->
  TraceID ->
  Bool ->
  [Scrutinee] ->
  DT.DecisionTree TM.Type TM.Term ->
  App Normal
reduceDataElim h m traceID isNoetic oets decisionTree = do
  let scrutinees =
        Scrutinees
          { closedScrutinees = oets,
            openedScrutinees = [],
            cursorAliases = IntMap.empty,
            openedTypes = []
          }
  if isNoetic || isInsideBoundaryQuote h
    then residualizeDataElim h m traceID isNoetic scrutinees decisionTree
    else do
      (scrutinees', decisionTree') <- resolveKnownSwitches h scrutinees decisionTree
      case decisionTree' of
        DT.Leaf _ e -> do
          let hOpened = withTypeValues (openedTypes scrutinees') h
          bindScrutinees hOpened m (closedScrutinees scrutinees') $ \hClosed -> do
            hLeaf <- resolveOpenedScrutineesAndAliases m hClosed scrutinees'
            expand hLeaf e
        _ ->
          residualizeDataElim h m traceID isNoetic scrutinees' decisionTree'

residualizeDataElim ::
  Handle ->
  Hint ->
  TraceID ->
  Bool ->
  Scrutinees ->
  DT.DecisionTree TM.Type TM.Term ->
  App Normal
residualizeDataElim h m traceID isNoetic scrutinees decisionTree = do
  let switchedCursors = DT.getSwitchedCursors decisionTree
  let isSubstitutable (o, e, _) = isNormalValue e && not (isInsideBoundaryQuote h) && S.notMember o switchedCursors
  let (substituted, residual) = partition isSubstitutable $ closedScrutinees scrutinees
  let (os, es, ts) = unzip3 residual
  let hOpened = withNormalized [(o, e) | (o, e, _) <- substituted] $ withTypeValues (openedTypes scrutinees) h
  (cursorBinders, hOs) <- enterCursors hOpened $ zipWith (\o t -> (m, VK.normal, o, t)) os ts
  hResidual <- resolveOpenedScrutineesAndAliases m hOs scrutinees
  decisionTree' <- inlineDecisionTree hResidual decisionTree
  let os' = map getBinderIdent cursorBinders
  registerResidual h $ m :< TM.DataElim traceID isNoetic (zip3 os' (map normalTerm es) ts) decisionTree'

bindScrutinees :: Handle -> Hint -> [Scrutinee] -> (Handle -> App Normal) -> App Normal
bindScrutinees h m scrutinees cont =
  case scrutinees of
    [] ->
      cont h
    (o, e, t) : rest
      | isNormalValue e ->
          bindScrutinees (withNormalized [(o, e)] h) m rest cont
      | otherwise -> do
          (binder, hRest) <- enterBinder h (m, VK.normal, o, t)
          cont' <- bindFloatedLocalDefs hRest $ bindScrutinees hRest m rest cont
          return $ asNormal $ m :< TM.Let binder (normalTerm e) (normalTerm cont')

resolveKnownSwitches ::
  Handle ->
  Scrutinees ->
  DT.DecisionTree TM.Type TM.Term ->
  App (Scrutinees, DT.DecisionTree TM.Type TM.Term)
resolveKnownSwitches h scrutinees tree =
  case tree of
    DT.Leaf {} ->
      return (scrutinees, tree)
    DT.Unreachable ->
      return (scrutinees, tree)
    DT.Switch (cursor, cursorType) (fallbackTree, caseList) -> do
      let cursor' = resolveCursorAlias scrutinees cursor
      known <- lookupKnownValue h scrutinees cursor'
      case known of
        Just (e, KnownData disc consImpTypes consArgs constructor) -> do
          stepDataElim h
          case findClause disc caseList of
            Nothing ->
              resolveKnownSwitches h scrutinees fallbackTree
            Just (consImpVars, fields, cont) -> do
              let scrutinees' = scrutinees {openedTypes = zip consImpVars consImpTypes ++ openedTypes scrutinees}
              scrutinees'' <- openScrutinee h scrutinees' cursor' e constructor consArgs fields
              resolveKnownSwitches h scrutinees'' cont
        Just (e, KnownLiteral size literal)
          | all DT.isLiteralCase caseList -> do
              stepDataElim h
              scrutinees' <- openScrutinee h scrutinees cursor' e (const e) [] []
              resolveKnownSwitches h scrutinees' $ fromMaybe fallbackTree $ findLiteralClause size literal caseList
        _ -> do
          (scrutinees', fallbackTree') <- resolveKnownSwitches h scrutinees fallbackTree
          (scrutinees'', caseList') <- mapAccumM (resolveKnownSwitchesInCase h) scrutinees' caseList
          return (scrutinees'', DT.Switch (cursor', cursorType) (fallbackTree', caseList'))
    DT.Select tag@(_, _, tagVar, tagType) selector cont -> do
      (scrutinees', selector') <- resolveKnownSwitches h scrutinees selector
      selectedLiterals <- nubOrdOn snd <$> getSelectedLiterals selector'
      case selectedLiterals of
        [(selected, _)] -> do
          stepDataElim h
          let tagScrutinee = (tagVar, asValue selected, tagType)
          resolveKnownSwitches h (scrutinees' {closedScrutinees = closedScrutinees scrutinees' ++ [tagScrutinee]}) cont
        _ -> do
          let selectedValues = S.fromList $ map snd selectedLiterals
          (scrutinees'', cont') <- resolveKnownSwitches h scrutinees' $ restrictLiteralCases tagVar selectedValues cont
          return (scrutinees'', DT.Select tag selector' cont')

resolveKnownSwitchesInCase ::
  Handle ->
  Scrutinees ->
  DT.Case TM.Type TM.Term ->
  App (Scrutinees, DT.Case TM.Type TM.Term)
resolveKnownSwitchesInCase h scrutinees decisionCase =
  case decisionCase of
    DT.LiteralCase mPat literal cont -> do
      (scrutinees', cont') <- resolveKnownSwitches h scrutinees cont
      return (scrutinees', DT.LiteralCase mPat literal cont')
    DT.ConsCase record -> do
      (scrutinees', cont') <- resolveKnownSwitches h scrutinees $ DT.cont record
      return (scrutinees', DT.ConsCase record {DT.cont = cont'})

stepDataElim :: Handle -> App ()
stepDataElim h = do
  liftIO $ incrementStep h
  detectPossibleInfiniteLoop h

lookupKnownValue :: Handle -> Scrutinees -> Ident -> App (Maybe (Normal, KnownValue))
lookupKnownValue h scrutinees cursor =
  case lookup cursor $ openedScrutinees scrutinees of
    Just (OpenedScrutinee {openedValue}) ->
      return $ (openedValue,) <$> asKnownValue openedValue
    Nothing ->
      case lookupSplit cursor $ closedScrutinees scrutinees of
        Nothing ->
          return Nothing
        Just ((e, cursorType), _) -> do
          e' <- reflectLiteral h cursorType e
          return $ (e',) <$> asKnownValue e'

asKnownValue :: Normal -> Maybe KnownValue
asKnownValue e =
  case normalTerm e of
    m :< TM.DataIntro attr@(AttrDI.Attr {discriminant}) consName dataArgs consImpTypes consArgs -> do
      let constructor args = do
            let e' = m :< TM.DataIntro attr consName dataArgs consImpTypes (map normalTerm args)
            Normal e' (all isNormalValue args)
      Just $ KnownData discriminant consImpTypes (map (asComponent e) consArgs) constructor
    term ->
      uncurry KnownLiteral <$> asLiteralTerm term

openScrutinee ::
  Handle ->
  Scrutinees ->
  Ident ->
  Normal ->
  ([Normal] -> Normal) ->
  [Normal] ->
  [(Ident, TM.Type)] ->
  App Scrutinees
openScrutinee h scrutinees cursor e constructor consArgs fields = do
  let fieldCursors = map fst fields
  case lookup cursor $ openedScrutinees scrutinees of
    Just (OpenedScrutinee {arguments}) -> do
      let aliases = IntMap.fromList [(Ident.toInt x, (x, y)) | (x, y) <- zip fieldCursors arguments, x /= y]
      return $ scrutinees {cursorAliases = IntMap.union aliases $ cursorAliases scrutinees}
    Nothing -> do
      fieldTypes <- mapM (inlineType' (withTypeValues (openedTypes scrutinees) h) . snd) fields
      let closed = maybe (closedScrutinees scrutinees) snd $ lookupSplit cursor $ closedScrutinees scrutinees
      let opened = OpenedScrutinee {openedValue = e, constructor, arguments = fieldCursors}
      return $
        scrutinees
          { closedScrutinees = closed ++ zip3 fieldCursors consArgs fieldTypes,
            openedScrutinees = (cursor, opened) : openedScrutinees scrutinees
          }

resolveCursorAlias :: Scrutinees -> Ident -> Ident
resolveCursorAlias scrutinees cursor =
  maybe cursor snd $ IntMap.lookup (Ident.toInt cursor) (cursorAliases scrutinees)

getSelectedLiterals :: DT.DecisionTree TM.Type TM.Term -> App [(TM.Term, Integer)]
getSelectedLiterals tree =
  case tree of
    DT.Leaf _ e@(m :< _) ->
      case asLiteralTerm e of
        Just (size, literal) ->
          return [(e, Wrap.unsignedOf size (L.asInt literal))]
        Nothing ->
          raiseCritical m "Expected a literal in a selector leaf"
    DT.Unreachable ->
      return []
    DT.Switch _ (fallbackTree, caseList) ->
      concat <$> mapM getSelectedLiterals (fallbackTree : map DT.getCaseBody caseList)
    DT.Select _ _ cont ->
      getSelectedLiterals cont

restrictLiteralCases ::
  Ident ->
  S.Set Integer ->
  DT.DecisionTree TM.Type TM.Term ->
  DT.DecisionTree TM.Type TM.Term
restrictLiteralCases cursor values tree =
  case tree of
    DT.Switch (cursor', cursorType) (fallbackTree, caseList)
      | cursor == cursor' ->
          DT.Switch (cursor', cursorType) (fallbackTree, filter (isSelectable values) caseList)
    _ ->
      tree

isSelectable :: S.Set Integer -> DT.Case TM.Type TM.Term -> Bool
isSelectable values decisionCase =
  case decisionCase of
    DT.LiteralCase _ literal _ ->
      S.member (L.asInt literal) values
    DT.ConsCase {} ->
      True

--  handle: {x := e1, y := e2}
--  opened: [ (z, (\a   -> Bar(a),    [y]))
--          , (w, (\a b -> Foo(a, b), [z, x]))
--          ]
-- ~> { x := e1
--    , y := e2
--    , z := Bar(e2)
--    , w := Foo(Bar(e2), e1)
--    }
resolveOpenedScrutineesAndAliases :: Hint -> Handle -> Scrutinees -> App Handle
resolveOpenedScrutineesAndAliases m h scrutinees = do
  h' <- resolveOpenedScrutinees m h $ openedScrutinees scrutinees
  return $ foldr resolveAlias h' $ cursorAliases scrutinees

resolveOpenedScrutinees :: Hint -> Handle -> [(Ident, OpenedScrutinee)] -> App Handle
resolveOpenedScrutinees m h context =
  case context of
    [] ->
      return h
    (cursor, OpenedScrutinee {..}) : rest -> do
      arguments' <- mapM (\x -> inlineNormal h (m :< TM.Var x)) arguments
      let h' = withNormalized [(cursor, constructor arguments')] h
      resolveOpenedScrutinees m h' rest

resolveAlias :: (Ident, Ident) -> Handle -> Handle
resolveAlias (alias, cursor) h = do
  let entry = maybe (RenamedTerm cursor) pendingEntry $ IntMap.lookup (Ident.toInt cursor) (pendingTerms h)
  withPendingTerms [(Ident.toInt alias, entry)] h

asComponent :: Normal -> TM.Term -> Normal
asComponent parent e =
  Normal e (isNormalValue parent || TM.isValue e)

expand :: Handle -> TM.Term -> App Normal
expand h term = do
  liftIO $ incrementStep h
  inlineNormal h term

registerResidual :: Handle -> TM.Term -> App Normal
registerResidual h term =
  if traceEnabled h
    then asNormal <$> liftIO (TraceSites.annotateRoot (traceHandle h) term)
    else return $ asNormal term

inlineType' :: Handle -> TM.Type -> App TM.Type
inlineType' h ty = do
  detectPossibleInfiniteLoop h
  case ty of
    _ :< TM.Tau ->
      return ty
    m :< TM.TyVar x ->
      fromMaybe ty <$> liftIO (lookupPendingType h m x)
    _ :< TM.TyVarGlobal {} ->
      return ty
    m :< TM.TyApp t args -> do
      t' <- inlineType' h t
      case t' of
        _ :< TM.TyVarGlobal _ dd
          | Just typeDefInfo <- Map.lookup dd (typeDefMap h),
            TypeDef.TypeDefInfo {TypeDef.typeDefParams = params, TypeDef.typeDefBody = body} <- typeDefInfo,
            length params == length args -> do
              args' <- mapM (inlineType' h) args
              let subType = Subst.makeTypeSubst (map getBinderIdent params) args'
              body' <- liftIO $ Subst.substType (substHandle h) subType body
              liftIO $ incrementStep h
              inlineType' (withoutPending h) body'
        _ -> do
          args' <- mapM (inlineType' h) args
          return $ m :< TM.TyApp t' args'
    m :< TM.Pi piKind piAttrs impParams expParams defaultParams cod -> do
      (impParams', h1) <- inlineTypeParams h impParams
      (expParams', _) <- inlineTermBinders h1 expParams
      (defaultParams', _) <- inlineTermBinders h1 defaultParams
      cod' <- inlineType' h1 cod
      return $ m :< TM.Pi piKind piAttrs impParams' expParams' defaultParams' cod'
    m :< TM.Data attr name es -> do
      es' <- mapM (inlineType' h) es
      return $ m :< TM.Data attr name es'
    m :< TM.Box t -> do
      t' <- inlineType' h t
      return $ m :< TM.Box t'
    m :< TM.BoxNoema t -> do
      t' <- inlineType' h t
      return $ m :< TM.BoxNoema t'
    m :< TM.Embed t -> do
      t' <- inlineType' h t
      return $ m :< TM.Embed t'
    m :< TM.Code attrs t -> do
      t' <- inlineType' h t
      return $ m :< TM.Code attrs t'
    _ :< TM.PrimType {} ->
      return ty
    _ :< TM.Void ->
      return ty
    m :< TM.Resource dd resourceID -> do
      return $ m :< TM.Resource dd resourceID

inlineLowMagic ::
  Handle ->
  LM.LowMagic BLT.BaseLowType TM.Type TM.Term ->
  App (LM.LowMagic BLT.BaseLowType TM.Type TM.Term)
inlineLowMagic h lowMagic =
  case lowMagic of
    LM.Cast from to value -> do
      from' <- inlineType' h from
      to' <- inlineType' h to
      value' <- inline' h value
      return $ LM.Cast from' to' value'
    LM.Store t unit value pointer -> do
      unit' <- inlineType' (withoutPending h) unit
      value' <- inline' h value
      pointer' <- inline' h pointer
      return $ LM.Store t unit' value' pointer'
    LM.Load t pointer -> do
      pointer' <- inline' h pointer
      return $ LM.Load t pointer'
    LM.Shift pointer offset -> do
      pointer' <- inline' h pointer
      offset' <- inline' h offset
      return $ LM.Shift pointer' offset'
    LM.Alloca t size -> do
      size' <- inline' h size
      return $ LM.Alloca t size'
    LM.External domList cod extFunName args varArgs -> do
      args' <- mapM (inline' h) args
      varArgs' <- mapM (bimapM (inline' h) pure) varArgs
      return $ LM.External domList cod extFunName args' varArgs'
    LM.Global name t ->
      return $ LM.Global name t
    LM.OpaqueValue e -> do
      e' <- inline' h e
      return $ LM.OpaqueValue e'
    LM.CallType func arg1 arg2 arg3 -> do
      func' <- inline' h func
      arg1' <- inline' h arg1
      arg2' <- inline' h arg2
      arg3' <- inline' h arg3
      return $ LM.CallType func' arg1' arg2' arg3'

withBinders :: [BinderF TM.Type] -> Handle -> Handle
withBinders xts h = do
  let attrs = foldr (\(_, k, x, _) -> IntMap.insert (Ident.toInt x) (VK.typeAttrs k)) (localTypeAttrs h) xts
  h {localTypeEnv = TM.insTypeEnv xts (localTypeEnv h), localTypeAttrs = attrs}

withCursorType :: Ident -> TM.Type -> Handle -> Handle
withCursorType x t h =
  h {localTypeEnv = IntMap.insert (Ident.toInt x) t (localTypeEnv h)}

inlineLetSeq :: Handle -> [(BinderF TM.Type, TM.Term)] -> App ([(BinderF TM.Type, TM.Term)], Handle)
inlineLetSeq =
  inlineLetSeqWith inline'

inlineLetSeqWith ::
  (Handle -> TM.Term -> App TM.Term) ->
  Handle ->
  [(BinderF TM.Type, TM.Term)] ->
  App ([(BinderF TM.Type, TM.Term)], Handle)
inlineLetSeqWith inlineValue h letSeq =
  case letSeq of
    [] ->
      return ([], h)
    (binder, e) : rest -> do
      binderInlined <- inlineTypeBinder h binder
      e' <- inlineValue h e
      (binder', h') <- enterBinder h binderInlined
      (rest', h'') <- inlineLetSeqWith inlineValue h' rest
      return ((binder', e') : rest', h'')

inlineTermBinders :: Handle -> [BinderF TM.Type] -> App ([BinderF TM.Type], Handle)
inlineTermBinders =
  inlineBinders enterBinder

inlineTypeParams :: Handle -> [BinderF TM.Type] -> App ([BinderF TM.Type], Handle)
inlineTypeParams =
  inlineBinders enterTypeBinder

inlineBinders ::
  (Handle -> BinderF TM.Type -> App (BinderF TM.Type, Handle)) ->
  Handle ->
  [BinderF TM.Type] ->
  App ([BinderF TM.Type], Handle)
inlineBinders enter h binders =
  case binders of
    [] ->
      return ([], h)
    binder : rest -> do
      (binder', h') <- inlineTypeBinder h binder >>= enter h
      (rest', h'') <- inlineBinders enter h' rest
      return (binder' : rest', h'')

inlineTypeBinder :: Handle -> BinderF TM.Type -> App (BinderF TM.Type)
inlineTypeBinder h (m, k, x, t) = do
  t' <- inlineType' h t
  return (m, k, x, t')

inlineDecisionTree ::
  Handle ->
  DT.DecisionTree TM.Type TM.Term ->
  App (DT.DecisionTree TM.Type TM.Term)
inlineDecisionTree h tree =
  case tree of
    DT.Leaf xs e -> do
      xs' <- liftIO $ concat <$> mapM (resolveLeafVar h) xs
      e' <- inline' h e
      return $ DT.Leaf xs' e'
    DT.Unreachable ->
      return DT.Unreachable
    DT.Switch (cursorVar, cursor) clauseList -> do
      cursorVar' <- liftIO $ resolveCursorVar h cursorVar
      cursor' <- inlineType' h cursor
      clauseList' <- inlineCaseList (withCursorType cursorVar' cursor' h) clauseList
      return $ DT.Switch (cursorVar', cursor') clauseList'
    DT.Select tag selector cont -> do
      selector' <- inlineDecisionTree h selector
      (tag', hCont) <- enterBinder h tag
      cont' <- inlineDecisionTree hCont cont
      return $ DT.Select tag' selector' cont'

inlineCaseList ::
  Handle ->
  DT.CaseList TM.Type TM.Term ->
  App (DT.CaseList TM.Type TM.Term)
inlineCaseList h (fallbackTree, clauseList) = do
  fallbackTree' <- inlineDecisionTree h fallbackTree
  clauseList' <- mapM (inlineCase h) clauseList
  return (fallbackTree', clauseList')

inlineCase ::
  Handle ->
  DT.Case TM.Type TM.Term ->
  App (DT.Case TM.Type TM.Term)
inlineCase h decisionCase = do
  case decisionCase of
    DT.LiteralCase mPat i cont -> do
      cont' <- inlineDecisionTree h cont
      return $ DT.LiteralCase mPat i cont'
    DT.ConsCase record@(DT.ConsCaseRecord {..}) -> do
      let (dataTerms, dataTypes) = unzip dataArgs
      dataTerms' <- mapM (inlineType' h) dataTerms
      dataTypes' <- mapM (inlineType' h) dataTypes
      (consImpBinders', hImp) <- inlineTypeParams h consImpBinders
      (consBinders', hArgs) <- inlineBinders enterCursor hImp consBinders
      cont' <- inlineDecisionTree hArgs cont
      return $
        DT.ConsCase
          record
            { DT.dataArgs = zip dataTerms' dataTypes',
              DT.consImpBinders = consImpBinders',
              DT.consBinders = consBinders',
              DT.cont = cont'
            }

findClause ::
  D.Discriminant ->
  [DT.Case TM.Type TM.Term] ->
  Maybe ([Ident], [(Ident, TM.Type)], DT.DecisionTree TM.Type TM.Term)
findClause consDisc clauseList =
  listToMaybe $ mapMaybe (DT.findCase consDisc) clauseList

findLiteralClause ::
  IntSize ->
  L.Literal ->
  [DT.Case TM.Type TM.Term] ->
  Maybe (DT.DecisionTree TM.Type TM.Term)
findLiteralClause size literal clauseList =
  case clauseList of
    [] ->
      Nothing
    clause : rest ->
      case clause of
        DT.LiteralCase _ literal' cont
          | Wrap.unsignedOf size (L.asInt literal) == Wrap.unsignedOf size (L.asInt literal') ->
              Just cont
        _ ->
          findLiteralClause size literal rest

reflectLiteral :: Handle -> TM.Type -> Normal -> App Normal
reflectLiteral h cursorType scrutinee =
  case (cursorType, normalTerm scrutinee) of
    (_ :< TM.Data _ dataName dataArgs, literal@(m :< TM.Prim _)) -> do
      representation <- liftIO $ OptimizableData.lookup (optDataHandle h) dataName
      case representation of
        Nothing ->
          return scrutinee
        Just od -> do
          DI.DataInfo {DI.consInfoList} <- Data.lookupOrCritical (dataHandle h) m dataName
          reflected <- findReflectedConstructor m dataName od consInfoList literal
          case reflected of
            Nothing ->
              return scrutinee
            Just (consInfo, consArgs) -> do
              let attr = AttrDI.Attr {dataName, discriminant = DI.discriminant consInfo, isConstLike = DI.isConstLike consInfo}
              return $ asValue $ m :< TM.DataIntro attr (DI.consName consInfo) dataArgs [] consArgs
    _ ->
      return scrutinee

findReflectedConstructor ::
  Hint ->
  DD.DefiniteDescription ->
  OD.OptimizableData ->
  [DI.ConsInfo a] ->
  TM.Term ->
  App (Maybe (DI.ConsInfo a, [TM.Term]))
findReflectedConstructor m dataName od consInfoList literal =
  case (od, consInfoList) of
    (OD.Enum, _) ->
      return $ do
        (size, value) <- asLiteralTerm literal
        let disc = Wrap.unsignedOf size (L.asInt value)
        consInfo <- find (\consInfo -> D.reify (DI.discriminant consInfo) == disc) consInfoList
        return (consInfo, [])
    (OD.Unary, [consInfo]) ->
      return $ Just (consInfo, [literal])
    (OD.Unary, _) ->
      raiseCritical m $ DataInfo.brokenUnaryMessage dataName

asLiteralTerm :: TM.Term -> Maybe (IntSize, L.Literal)
asLiteralTerm term =
  case term of
    _ :< TM.Prim (PV.Int _ size value) ->
      Just (size, L.Int value)
    _ :< TM.Prim (PV.Rune rune) ->
      Just (IntSize32, L.Rune rune)
    _ ->
      Nothing

lookupSplit :: Ident -> [(Ident, b, c)] -> Maybe ((b, c), [(Ident, b, c)])
lookupSplit cursor =
  lookupSplit' cursor []

lookupSplit' :: Ident -> [(Ident, b, c)] -> [(Ident, b, c)] -> Maybe ((b, c), [(Ident, b, c)])
lookupSplit' cursor acc oets =
  case oets of
    [] ->
      Nothing
    oet@(o, e, t) : rest ->
      if o == cursor
        then Just ((e, t), reverse acc ++ rest)
        else lookupSplit' cursor (oet : acc) rest

type DefaultFrameContext = (DD.DefiniteDescription, Hint, TraceID)

bindParameters ::
  Handle ->
  Subst.TypeSubst ->
  Maybe DefaultFrameContext ->
  [(BinderF TM.Type, ParameterSource)] ->
  ([Normal] -> [BinderF TM.Type] -> App Normal) ->
  App Normal
bindParameters h subType defaultFrameCtx params cont =
  bindParameters' h (withoutPending h) subType defaultFrameCtx params [] [] cont

bindParameters' ::
  Handle ->
  Handle ->
  Subst.TypeSubst ->
  Maybe DefaultFrameContext ->
  [(BinderF TM.Type, ParameterSource)] ->
  [Normal] ->
  [BinderF TM.Type] ->
  ([Normal] -> [BinderF TM.Type] -> App Normal) ->
  App Normal
bindParameters' h hDefault subType defaultFrameCtx params values letBinders cont =
  case params of
    [] ->
      cont (reverse values) (reverse letBinders)
    ((mx, k, x, t), source) : rest -> do
      e <- case source of
        GivenArgument e ->
          return e
        DefaultValue defaultValue -> do
          liftIO $ incrementStep h
          detectPossibleInfiniteLoop h
          defaultValue' <- refreshDefaultValue h defaultFrameCtx subType defaultValue
          inlineNormal hDefault defaultValue'
      if isNormalValue e
        then do
          let hDefault' = withNormalized [(x, e)] hDefault
          bindParameters' h hDefault' subType defaultFrameCtx rest (e : values) letBinders cont
        else do
          t' <- liftIO (Subst.substType (substHandle h) subType t) >>= inlineType' (withoutPending h)
          v <- liftIO $ Sym.newIdentFromIdent (gensymHandle h) x
          liftIO $ modifyIORef' (emittedBinders h) (IntSet.insert (Ident.toInt v))
          let binder = (mx, k, v, t')
          let value = asValue $ mx :< TM.Var v
          let hDefault' = withBinders [binder] $ withNormalized [(x, value)] hDefault
          cont' <- bindFloatedLocalDefs h $ bindParameters' h hDefault' subType defaultFrameCtx rest (value : values) (binder : letBinders) cont
          return $ asNormal $ mx :< TM.Let binder (normalTerm e) (normalTerm cont')

refreshDefaultValue :: Handle -> Maybe DefaultFrameContext -> Subst.TypeSubst -> TM.Term -> App TM.Term
refreshDefaultValue h defaultFrameCtx subType defaultValue =
  case defaultFrameCtx of
    Just (dd, callHint, callTraceID)
      | traceEnabled h -> do
          (annotated, siteIDs) <- liftIO $ TraceSites.annotate (traceHandle h) defaultValue
          remapping <- prepareTraceRemapping h dd TermTrace.DefaultValueFrame siteIDs callHint callTraceID
          liftIO $ Subst.substAndRefresh (substHandle h) remapping (Subst.typeOnly subType) annotated
    _ ->
      liftIO $ Subst.substAndRefresh (substHandle h) Nothing (Subst.typeOnly subType) defaultValue

prepareTraceRemapping ::
  Handle ->
  DD.DefiniteDescription ->
  TermTrace.FrameKind ->
  IntSet.IntSet ->
  Hint ->
  TraceID ->
  App (Maybe TermTrace.Remapping)
prepareTraceRemapping h dd frameKind traceSiteIDs callHint callTraceID = do
  if not (traceEnabled h) || IntSet.null traceSiteIDs
    then return Nothing
    else do
      remapping <-
        liftIO $ TermTrace.registerExpansion (traceHandle h) dd callHint callTraceID frameKind traceSiteIDs
      return $ Just remapping

toFrameKind :: DefKind -> TermTrace.FrameKind
toFrameKind defKind = do
  case defKind of
    Define ->
      TermTrace.DefineFrame
    Inline ->
      TermTrace.InlineFrame
    Template ->
      TermTrace.TemplateFrame
    DefineMeta ->
      TermTrace.DefineMetaFrame
    DataIntro ->
      TermTrace.DataIntroFrame

beginInstance :: Handle -> DD.DefiniteDescription -> InstanceKey -> DD.DefiniteDescription -> App ()
beginInstance h dd instanceKey instanceName = do
  let Handle {instanceTable} = h
  liftIO $ modifyIORef' instanceTable $ Map.insertWith OrdMap.union dd (OrdMap.singleton instanceKey instanceName)

completeInstance :: Handle -> Stmt.Stmt -> App ()
completeInstance h stmt = do
  let Handle {pendingInstanceDefs} = h
  liftIO $ modifyIORef' pendingInstanceDefs (stmt :)

lookupInstance :: Handle -> DD.DefiniteDescription -> InstanceKey -> App (Maybe DD.DefiniteDescription)
lookupInstance h dd instanceKey = do
  let Handle {instanceTable} = h
  table <- liftIO $ readIORef instanceTable
  return $ Map.lookup dd table >>= OrdMap.lookup instanceKey

makeInstanceKey :: Handle -> Hint -> [TM.Type] -> App (InstanceKey, [Ident])
makeInstanceKey h m impArgs' = do
  let (instanceTypeKeys, callerTypeVars) = makeTypeKeys impArgs'
  instanceVarKeys <- forM callerTypeVars $ \x -> do
    kind <- lookupLocalTypeOrCritical h m x
    return (makeClosedTypeKey kind, lookupTypeVarAttrs h x)
  let instanceTropeKey = nubOrd $ map Stmt.tropeEntryHelperName $ getActiveTropeEntryList h
  return (InstanceKey {..}, callerTypeVars)

lookupLocalTypeOrCritical :: Handle -> Hint -> Ident -> App TM.Type
lookupLocalTypeOrCritical h m x = do
  mt <- liftIO $ lookupLocalType h x
  case mt of
    Just t ->
      return t
    Nothing ->
      raiseCritical m $ "The type of `" <> Ident.toText' x <> "` is unknown"

lookupTypeVarAttrs :: Handle -> Ident -> S.Set VK.TypeAttr
lookupTypeVarAttrs h x =
  IntMap.findWithDefault S.empty (Ident.toInt x) (localTypeAttrs h)

lookupActiveTropeEntry :: Handle -> DD.DefiniteDescription -> [TM.Type] -> Maybe Stmt.TropeEntry
lookupActiveTropeEntry h targetName targetArgs =
  find (isEntryFor targetName targetArgs) (getActiveTropeEntryList h)

isEntryFor :: DD.DefiniteDescription -> [TM.Type] -> Stmt.TropeEntry -> Bool
isEntryFor targetName targetArgs tropeEntry = do
  let isSameName = Stmt.tropeEntryTargetName tropeEntry == targetName
  let isSameArgs = TermEq.eqTypes (Stmt.tropeEntryTargetArgs tropeEntry) targetArgs
  isSameName && isSameArgs

retargetTag :: Handle -> Hint -> Stmt.TropeEntry -> App ()
retargetTag h mUse activeTropeEntry = do
  let SavedHint mDef = Stmt.tropeEntryHint activeTropeEntry
  liftIO $ Tag.retarget (tagHandle h) mUse mDef

activateTropes :: Handle -> Hint -> [DD.DefiniteDescription] -> App [Stmt.TropeEntry]
activateTropes h m tropeNames = do
  tropeEntryLists <- mapM (lookupTropeOrCritical h m) tropeNames
  return $ reverse $ concat tropeEntryLists

lookupTropeOrCritical :: Handle -> Hint -> DD.DefiniteDescription -> App [Stmt.TropeEntry]
lookupTropeOrCritical h m tropeName = do
  case Map.lookup tropeName (tropeMap h) of
    Just tropeEntryList ->
      return tropeEntryList
    Nothing ->
      raiseCritical m $ "Unknown trope: `" <> DD.reify tropeName <> "`"

createInstanceName :: Handle -> DD.DefiniteDescription -> App DD.DefiniteDescription
createInstanceName h dd = do
  identity <- liftIO $ Gensym.newCount (gensymHandle h)
  return $ DD.getInstanceDD (instanceOwner h) dd identity

withMacroHint :: Handle -> DD.DefiniteDescription -> DefKind -> Hint -> App a -> App a
withMacroHint h dd defKind hint action = do
  let Handle {macroCallStack} = h
  liftIO $ modifyIORef' macroCallStack ((dd, defKind, hint) :)
  result <- action
  liftIO $ modifyIORef' macroCallStack (drop 1)
  return result

generalizeOverTypeVars :: Handle -> Hint -> [Ident] -> TD.Definition -> App TD.Definition
generalizeOverTypeVars h m typeVars definition = do
  freshTypeVars <- liftIO $ mapM (Sym.newIdentFromIdent (gensymHandle h)) typeVars
  kinds <- mapM (lookupLocalTypeOrCritical h m) typeVars
  let renaming = IntMap.fromList $ zipWith (\x x' -> (Ident.toInt x, Subst.TypeRenaming x')) typeVars freshTypeVars
  renamed <- liftIO $ Subst.substDefinition (substHandle h) (Subst.typeOnly renaming) definition
  let varKinds = map (\x -> VK.normal {VK.typeAttrs = lookupTypeVarAttrs h x}) typeVars
  let freshImpParams = zipWith3 (\x' k kind -> (m, k, x', kind)) freshTypeVars varKinds kinds
  return renamed {TD.impParams = freshImpParams ++ TD.impParams renamed}

templateFromDefInfo :: DD.DefiniteDescription -> DefInfo -> TemplateDef
templateFromDefInfo dd defInfo = do
  let DefInfo {defImpParams, defExpParams, defDefaultParams, defBody, codType} = defInfo
  TemplateDef
    { templateName = dd,
      templateImpParams = defImpParams,
      templateExpParams = defExpParams,
      templateDefaultParams = defDefaultParams,
      templateBody = defBody,
      templateCodType = codType,
      templateCapturedVars = [],
      templateCapturedTypeVars = []
    }

instantiateTemplate ::
  Handle ->
  Hint ->
  Hint ->
  TraceID ->
  CC.CallConv TM.Type ->
  [TM.Type] ->
  [Normal] ->
  [Maybe TM.Term] ->
  TemplateDef ->
  App Normal
instantiateTemplate h m mUse callTraceID conv impArgs expArgs defaultArgs template = do
  let TemplateDef {..} = template
  let hasSameImpArity = length templateImpParams == length impArgs
  let hasSameExpArity = length templateExpParams == length expArgs
  let hasSameDefaultArity = length templateDefaultParams == length defaultArgs
  unless (hasSameImpArity && hasSameExpArity && hasSameDefaultArity) $ do
    raiseCritical m $
      "The arity of an application of `"
        <> DD.reify templateName
        <> "` doesn't match its definition"
  let (subType, params) = makeParameters templateImpParams templateExpParams templateDefaultParams impArgs expArgs defaultArgs
  liftIO $ chargeSteps h (sum (map TM.getTypeSize impArgs))
  detectPossibleInfiniteLoop h
  let capturedTypeArgs = map (\x -> m :< TM.TyVar x) templateCapturedTypeVars
  (instanceKey, callerTypeVars) <- makeInstanceKey h m (impArgs ++ capturedTypeArgs)
  (instanceTemplate, instanceSubType) <- getInstanceTemplate h mUse subType impArgs template
  instanceName <- findOrCreateTemplateInstance h m (CC.isDestinationPassing conv) instanceTemplate instanceKey callerTypeVars instanceSubType
  let typeArgs = map (\x -> m :< TM.TyVar x) callerTypeVars
  let capturedTerms = map (\(_, _, x, _) -> m :< TM.Var x) templateCapturedVars
  let argCount = length expArgs + length defaultArgs
  let argConvs = replicate (length capturedTerms) CC.Plain ++ CC.argumentsFor argCount conv
  let attr = (AttrVG.new (Arity.fromInt $ length capturedTerms + argCount)) {AttrVG.isDestinationPassing = CC.isDestinationPassing conv}
  let instanceVar = m :< TM.VarGlobal attr instanceName
  let callInstance expArgs' defaultArgs' =
        registerResidual h $ m :< TM.PiElim callTraceID (CC.withArguments argConvs conv) instanceVar typeArgs (capturedTerms ++ expArgs') defaultArgs'
  expandDefaultArgs h (GlobalOwner templateName) subType Nothing params (map normalTerm expArgs) defaultArgs callInstance

expandDefaultArgs ::
  Handle ->
  DefaultOwner ->
  Subst.TypeSubst ->
  Maybe DefaultFrameContext ->
  [(BinderF TM.Type, ParameterSource)] ->
  [TM.Term] ->
  [Maybe TM.Term] ->
  ([TM.Term] -> [Maybe TM.Term] -> App Normal) ->
  App Normal
expandDefaultArgs h owner subType defaultFrameCtx params expArgs defaultArgs makeCall =
  if S.member owner (expandingDefaults h)
    then makeCall expArgs defaultArgs
    else do
      let hDefault = h {expandingDefaults = S.insert owner (expandingDefaults h)}
      bindParameters hDefault subType defaultFrameCtx params $ \values _ -> do
        let (expValues, defaultValues) = splitAt (length expArgs) (map normalTerm values)
        makeCall expValues (map Just defaultValues)

getInstanceTemplate ::
  Handle ->
  Hint ->
  Subst.TypeSubst ->
  [TM.Type] ->
  TemplateDef ->
  App (TemplateDef, Subst.TypeSubst)
getInstanceTemplate h mUse subType impArgs template = do
  let TemplateDef {..} = template
  case lookupActiveTropeEntry h templateName impArgs of
    Just tropeEntry -> do
      retargetTag h mUse tropeEntry
      let helperName = Stmt.tropeEntryHelperName tropeEntry
      let entryParams = Stmt.tropeEntryExpParams tropeEntry ++ Stmt.tropeEntryDefaultParams tropeEntry
      let templateParams = templateExpParams ++ map fst templateDefaultParams
      let renaming = IntMap.fromList $ zipWith (\(_, _, x, _) (mx, _, y, _) -> (Ident.toInt x, Subst.TermValue (mx :< TM.Var y))) templateParams entryParams
      let entrySubst = Subst.Subst {Subst.termSubst = renaming, Subst.typeSubst = subType}
      defaultValues <- liftIO $ mapM (Subst.subst (substHandle h) entrySubst . snd) templateDefaultParams
      let entryTemplate =
            template
              { templateName = helperName,
                templateExpParams = Stmt.tropeEntryExpParams tropeEntry,
                templateDefaultParams = zip (Stmt.tropeEntryDefaultParams tropeEntry) defaultValues,
                templateBody = Stmt.tropeEntryBody tropeEntry,
                templateCodType = Stmt.tropeEntryCodType tropeEntry
              }
      return (entryTemplate, IntMap.empty)
    Nothing ->
      return (template, subType)

findOrCreateTemplateInstance ::
  Handle ->
  Hint ->
  IsDestinationPassing ->
  TemplateDef ->
  InstanceKey ->
  [Ident] ->
  Subst.TypeSubst ->
  App DD.DefiniteDescription
findOrCreateTemplateInstance h m isDestinationPassing template instanceKey callerTypeVars subType = do
  let TemplateDef {..} = template
  findOrCreateInstance h templateName instanceKey $ \instanceName -> do
    let templateDefinition =
          TD.Definition
            { TD.impParams = [],
              TD.expParams = templateExpParams,
              TD.defaultParams = templateDefaultParams,
              TD.codType = templateCodType,
              TD.body = templateBody
            }
    inlined <- inlineInstanceDefinition h m templateName Template (Subst.typeOnly subType) templateCapturedVars templateDefinition
    TD.Definition {..} <- generalizeOverTypeVars h m callerTypeVars inlined
    return $ Stmt.StmtDefineTerm False isDestinationPassing S.empty SK.Define (SavedHint m) instanceName impParams expParams defaultParams codType body

findOrCreateRunTimeInstance :: Handle -> Hint -> DD.DefiniteDescription -> DefInfo -> App DD.DefiniteDescription
findOrCreateRunTimeInstance h m dd defInfo = do
  let DefInfo {defImpParams, defExpParams, defDefaultParams, defBody, codType, defTypeAttrs} = defInfo
  let definition =
        TD.Definition
          { TD.impParams = defImpParams,
            TD.expParams = defExpParams,
            TD.defaultParams = defDefaultParams,
            TD.codType = codType,
            TD.body = defBody
          }
  (instanceKey, _) <- makeInstanceKey h m []
  findOrCreateInstance h dd instanceKey $ \instanceName -> do
    inlined <- inlineInstanceDefinition h m dd DefineMeta (Subst.typeOnly IntMap.empty) [] definition
    let TD.Definition {TD.impParams, TD.expParams, TD.defaultParams, TD.codType = codType', TD.body} = inlined
    return $ Stmt.StmtDefineTerm False False defTypeAttrs SK.Define (SavedHint m) instanceName impParams expParams defaultParams codType' body

findOrCreateInstance :: Handle -> DD.DefiniteDescription -> InstanceKey -> (DD.DefiniteDescription -> App Stmt.Stmt) -> App DD.DefiniteDescription
findOrCreateInstance h dd instanceKey makeStmt = do
  mInstanceName <- lookupInstance h dd instanceKey
  case mInstanceName of
    Just instanceName ->
      return instanceName
    Nothing -> do
      instanceName <- createInstanceName h dd
      beginInstance h dd instanceKey instanceName
      makeStmt instanceName >>= completeInstance h
      return instanceName

inlineInstanceDefinition ::
  Handle ->
  Hint ->
  DD.DefiniteDescription ->
  DefKind ->
  Subst.Subst ->
  [BinderF TM.Type] ->
  TD.Definition ->
  App TD.Definition
inlineInstanceDefinition h m dd defKind sub capturedVars definition = do
  TD.Definition {..} <- liftIO $ Subst.substAndRefreshDefinition (substHandle h) sub definition
  let hBody = withBinders (impParams ++ expParams ++ map fst defaultParams) $ enterInstanceBody h
  impParams' <- mapM (inlineTypeBinder hBody) impParams
  expParams' <- mapM (inlineTypeBinder hBody) $ capturedVars ++ expParams
  defaultParams' <- mapM (bimapM (inlineTypeBinder hBody) (inline' hBody)) defaultParams
  codType' <- inlineType' hBody codType
  body' <- withMacroHint h dd defKind m $ inline' hBody body
  return
    TD.Definition
      { TD.impParams = impParams',
        TD.expParams = expParams',
        TD.defaultParams = defaultParams',
        TD.codType = codType',
        TD.body = body'
      }

getCapturedVars :: Handle -> Hint -> TM.Term -> App ([BinderF TM.Type], [Ident])
getCapturedVars h m templateTerm = do
  templateMap <- liftIO $ readIORef (localTemplateMap h)
  let enclosingTemplates = mapMaybe (`Map.lookup` templateMap) $ globalNames templateTerm
  let inheritedVars = map getBinderIdent $ concatMap templateCapturedVars enclosingTemplates
  let termVars = nubOrd $ map snd (freeTermVarsWithHints templateTerm) ++ inheritedVars
  termVarTypes <- mapM (lookupLocalTypeOrCritical h m) termVars
  let inheritedTypeVars = S.fromList $ concatMap templateCapturedTypeVars enclosingTemplates
  let typeVars = S.difference (S.unions $ TM.freeVars templateTerm : inheritedTypeVars : map TM.freeVarsType termVarTypes) (S.fromList termVars)
  let capturedVars = zipWith (\x t -> (m, VK.normal, x, t)) termVars termVarTypes
  return (capturedVars, S.toList typeVars)

registerLocalTemplate :: Handle -> Hint -> LocalDef -> App TemplateDef
registerLocalTemplate h m localDef = do
  let LocalDef {localDefAttr, localDefBinder = (_, _, x, _), localDefImpParams, localDefExpParams, localDefDefaultParams, localDefBody} = localDef
  let g = DD.getLocalTemplateDD (Ident.toText x) (AttrL.identity localDefAttr)
  templateMap <- liftIO $ readIORef (localTemplateMap h)
  case Map.lookup g templateMap of
    Just template ->
      return template
    Nothing -> do
      let selfArity = Arity.fromInt $ length localDefImpParams + length localDefExpParams + length localDefDefaultParams
      let gTerm = m :< TM.VarGlobal (AttrVG.new selfArity) g
      let sub = Subst.termOnly $ IntMap.singleton (Ident.toInt x) (Subst.TermValue gTerm)
      body' <- liftIO $ Subst.subst (substHandle h) sub localDefBody >>= bindReferencedLocalDefs h
      defaultParams' <- liftIO $ Subst.substDefaultValues (substHandle h) sub localDefDefaultParams >>= mapM (traverse (bindReferencedLocalDefs h))
      let closedDef = localDef {localDefDefaultParams = defaultParams', localDefBody = body'}
      (capturedVars, capturedTypeVars) <- getCapturedVars h m (bindLocalDef closedDef (m :< TM.Var x))
      let template =
            TemplateDef
              { templateName = g,
                templateImpParams = localDefImpParams,
                templateExpParams = localDefExpParams,
                templateDefaultParams = defaultParams',
                templateBody = body',
                templateCodType = AttrL.codType localDefAttr,
                templateCapturedVars = capturedVars,
                templateCapturedTypeVars = capturedTypeVars
              }
      liftIO $ modifyIORef' (localTemplateMap h) $ Map.insert g template
      return template

bindReferencedLocalDefs :: Handle -> TM.Term -> IO TM.Term
bindReferencedLocalDefs h term = do
  referencedDefs <- collectReferencedLocalDefs h term
  return $ foldr bindLocalDef term referencedDefs

collectReferencedLocalDefs :: Handle -> TM.Term -> IO [LocalDef]
collectReferencedLocalDefs h term = do
  localDefs <- readIORef (localDefMap h)
  let collect found pending =
        case pending of
          [] ->
            found
          x : rest
            | IntMap.member (Ident.toInt x) found ->
                collect found rest
            | Just localDef <- IntMap.lookup (Ident.toInt x) localDefs -> do
                collect (IntMap.insert (Ident.toInt x) localDef found) (S.toList (getLocalDefVars localDef) ++ rest)
            | otherwise ->
                collect found rest
  let found = collect IntMap.empty (S.toList (TM.freeVars term))
  return $ sortOn (AttrL.identity . localDefAttr) $ IntMap.elems found

canReduceLocalDefKind :: Handle -> LDK.LocalDefKind -> Bool
canReduceLocalDefKind h kind =
  case kind of
    LDK.DefineMeta ->
      isCompileStage (currentStage h)
    _ ->
      not $ O.isOpaque $ LDK.toOpacity kind

isInsideBoundaryQuote :: Handle -> Bool
isInsideBoundaryQuote h =
  isInsideBoundaryUnquote h && not (isCompileStage (currentStage h))

isCompileStage :: Int -> Bool
isCompileStage stage =
  stage >= 1

raiseUseBeforeDefinition :: Handle -> Hint -> DD.DefiniteDescription -> App a
raiseUseBeforeDefinition h m dd =
  raiseError m $
    "`" <> ModulePath.renderDD (modulePathMap h) dd <> "` cannot be evaluated before its definition"

canInlineDefKind :: Handle -> DefKind -> Bool
canInlineDefKind h dk =
  case dk of
    Define ->
      False
    DefineMeta ->
      isCompileStage (currentStage h)
    _ ->
      True
