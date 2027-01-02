module Language.Term.Subst
  ( Handle,
    new,
    TermEntry (..),
    TypeEntry (..),
    TermSubst,
    TypeSubst,
    Subst (..),
    termOnly,
    typeOnly,
    makeTypeSubst,
    subst,
    substIfChanged,
    substAndRefresh,
    substType,
    refresh,
    refreshTypeBinders,
    refreshTermBinders,
    substDefinition,
    substAndRefreshDefinition,
    substDefaultValues,
  )
where

import Control.Comonad.Cofree
import Data.IntMap qualified as IntMap
import Gensym.Gensym qualified as Gensym
import Gensym.Handle qualified as Gensym
import Language.Common.Attr.Lam qualified as AttrL
import Language.Common.BaseLowType qualified as BLT
import Language.Common.Binder
import Language.Common.CallConv qualified as CC
import Language.Common.CreateSymbol qualified as Gensym
import Language.Common.DecisionTree qualified as DT
import Language.Common.Ident
import Language.Common.Ident.Reify qualified as Ident
import Language.Common.LowMagic qualified as LM
import Language.Common.Magic qualified as M
import Language.Common.VarKind qualified as VK
import Language.Term.Definition qualified as TD
import Language.Term.Term qualified as TM
import Language.Term.Trace qualified as TermTrace
import Language.Term.TraceSites qualified as TraceSites
import Logger.Hint (Hint)

data TermEntry
  = TermRenaming Ident
  | TermValue TM.Term

data TypeEntry
  = TypeRenaming Ident
  | TypeValue TM.Type

type TermSubst =
  IntMap.IntMap TermEntry

type TypeSubst =
  IntMap.IntMap TypeEntry

data Subst = Subst
  { termSubst :: TermSubst,
    typeSubst :: TypeSubst
  }

termOnly :: TermSubst -> Subst
termOnly sub =
  Subst {termSubst = sub, typeSubst = IntMap.empty}

typeOnly :: TypeSubst -> Subst
typeOnly sub =
  Subst {termSubst = IntMap.empty, typeSubst = sub}

makeTypeSubst :: [Ident] -> [TM.Type] -> TypeSubst
makeTypeSubst xs ts =
  IntMap.fromList $ zip (map Ident.toInt xs) (map TypeValue ts)

data Handle = Handle
  { gensymHandle :: Gensym.Handle,
    shouldRefreshBinders :: Bool,
    traceMapper :: Maybe TermTrace.Remapping
  }

new :: Gensym.Handle -> Handle
new gensymHandle = do
  let shouldRefreshBinders = False
  let traceMapper = Nothing
  Handle {..}

newtype Level
  = Level Int
  deriving (Eq, Ord)

rootLevel :: Level
rootLevel =
  Level 0

nextLevel :: Level -> Level
nextLevel (Level level) =
  Level (level + 1)

noRenamedLevel :: Level
noRenamedLevel =
  Level maxBound

data Env = Env
  { termEntries :: TermSubst,
    typeEntries :: TypeSubst,
    termRenaming :: IntMap.IntMap (Ident, Level),
    typeRenaming :: IntMap.IntMap (Ident, Level),
    depth :: Level
  }

initialEnv :: Subst -> Env
initialEnv sub =
  Env
    { termEntries = termSubst sub,
      typeEntries = typeSubst sub,
      termRenaming = IntMap.empty,
      typeRenaming = IntMap.empty,
      depth = rootLevel
    }

data Change
  = Unchanged
  | Changed !Bool !Level

instance Semigroup Change where
  Unchanged <> change =
    change
  change <> Unchanged =
    change
  Changed isAltered1 renamedLevel1 <> Changed isAltered2 renamedLevel2 =
    Changed (isAltered1 || isAltered2) (min renamedLevel1 renamedLevel2)

instance Monoid Change where
  mempty =
    Unchanged

data Outcome a
  = Kept
  | Made a !Bool !Level

changeOf :: Outcome a -> Change
changeOf outcome =
  case outcome of
    Kept ->
      Unchanged
    Made _ isAltered renamedLevel ->
      Changed isAltered renamedLevel

changes :: [Outcome a] -> Change
changes =
  foldMap changeOf

valueOr :: a -> Outcome a -> a
valueOr original outcome =
  case outcome of
    Kept ->
      original
    Made x _ _ ->
      x

values :: [a] -> [Outcome a] -> [a]
values =
  zipWith valueOr

altered :: a -> Outcome a
altered x =
  Made x True noRenamedLevel

release :: Env -> Change -> Change
release env change =
  case change of
    Changed isAltered renamedLevel
      | renamedLevel >= depth env ->
          Changed isAltered noRenamedLevel
    _ ->
      change

{-# INLINE build #-}
build :: Change -> a -> Outcome a
build change x =
  case change of
    Changed isAltered renamedLevel
      | isAltered || renamedLevel /= noRenamedLevel ->
          Made x isAltered renamedLevel
    _ ->
      Kept

{-# INLINE buildTraced #-}
buildTraced :: Handle -> Hint -> Change -> TM.TermF TM.Term -> Outcome TM.Term
buildTraced h m change node =
  case traceMapper h of
    Nothing ->
      build change (m :< node)
    Just remapping -> do
      let node' = TraceSites.setTraceID (TermTrace.remapOrKeep remapping $ TraceSites.traceIDOf node) node
      case change of
        Changed _ renamedLevel ->
          Made (m :< node') True renamedLevel
        Unchanged ->
          Made (m :< node') True noRenamedLevel

subst :: Handle -> Subst -> TM.Term -> IO TM.Term
subst h sub term =
  valueOr term <$> substTerm h (initialEnv sub) term

substIfChanged :: Handle -> Subst -> TM.Term -> IO (Maybe TM.Term)
substIfChanged h sub term = do
  outcome <- substTerm h (initialEnv sub) term
  case outcome of
    Kept ->
      return Nothing
    Made e _ _ ->
      return $ Just e

substAndRefresh :: Handle -> Maybe TermTrace.Remapping -> Subst -> TM.Term -> IO TM.Term
substAndRefresh h traceMapper =
  subst (h {shouldRefreshBinders = True, traceMapper})

substType :: Handle -> TypeSubst -> TM.Type -> IO TM.Type
substType h sub ty =
  valueOr ty <$> substTy h (initialEnv (typeOnly sub)) ty

refresh :: Handle -> TM.Term -> IO TM.Term
refresh h =
  subst (h {shouldRefreshBinders = True}) (typeOnly IntMap.empty)

substDefinition :: Handle -> Subst -> TD.Definition -> IO TD.Definition
substDefinition h sub definition = do
  let TD.Definition {..} = definition
  (impParams', env1) <- substTypeBinders h (initialEnv sub) impParams
  (expParams', env2) <- substTermBinders h env1 expParams
  (defaultParams', env3) <- substLetSeq h env2 defaultParams
  codType' <- substTy h env3 codType
  body' <- substTerm h env3 body
  return
    TD.Definition
      { TD.impParams = values impParams impParams',
        TD.expParams = values expParams expParams',
        TD.defaultParams = valueOr defaultParams defaultParams',
        TD.codType = valueOr codType codType',
        TD.body = valueOr body body'
      }

substDefaultValues :: Handle -> Subst -> [(BinderF TM.Type, TM.Term)] -> IO [(BinderF TM.Type, TM.Term)]
substDefaultValues h sub =
  mapM $ \(binder, value) -> do
    value' <- subst h sub value
    return (binder, value')

substAndRefreshDefinition :: Handle -> Subst -> TD.Definition -> IO TD.Definition
substAndRefreshDefinition h =
  substDefinition (h {shouldRefreshBinders = True})

refreshTypeBinders :: Handle -> TypeSubst -> [BinderF TM.Type] -> IO ([BinderF TM.Type], TypeSubst)
refreshTypeBinders h sub binders = do
  (binders', env) <- substTypeBinders (h {shouldRefreshBinders = True}) (initialEnv (typeOnly sub)) binders
  let renamings = IntMap.map (\(x', _) -> TypeRenaming x') (typeRenaming env)
  return (values binders binders', IntMap.union renamings (typeEntries env))

refreshTermBinders :: Handle -> TypeSubst -> [BinderF TM.Type] -> IO [BinderF TM.Type]
refreshTermBinders h sub binders = do
  (binders', _) <- substTermBinders (h {shouldRefreshBinders = True}) (initialEnv (typeOnly sub)) binders
  return $ values binders binders'

renamedVariable :: Handle -> IntMap.IntMap (Ident, Level) -> Ident -> Maybe (Outcome Ident)
renamedVariable h renaming x = do
  (x', level) <- IntMap.lookup (Ident.toInt x) renaming
  return $ Made x' (shouldRefreshBinders h) level

bindTermIdent :: Handle -> Env -> Ident -> IO (Outcome Ident, Env)
bindTermIdent h env x = do
  x' <- Gensym.newIdentFromIdent (gensymHandle h) x
  let key = Ident.toInt x
  let level = depth env
  let env' =
        env
          { termEntries = IntMap.delete key (termEntries env),
            termRenaming = IntMap.insert key (x', level) (termRenaming env),
            depth = nextLevel level
          }
  return (Made x' (shouldRefreshBinders h) level, env')

bindTypeIdent :: Handle -> Env -> Ident -> IO (Outcome Ident, Env)
bindTypeIdent h env x = do
  x' <- Gensym.newIdentFromIdent (gensymHandle h) x
  let key = Ident.toInt x
  let level = depth env
  let env' =
        env
          { typeEntries = IntMap.delete key (typeEntries env),
            typeRenaming = IntMap.insert key (x', level) (typeRenaming env),
            depth = nextLevel level
          }
  return (Made x' (shouldRefreshBinders h) level, env')

substBinderWith ::
  (Handle -> Env -> Ident -> IO (Outcome Ident, Env)) ->
  Handle ->
  Env ->
  BinderF TM.Type ->
  IO (Outcome (BinderF TM.Type), Env)
substBinderWith bindIdent h env (m, k, x, t) = do
  t' <- substTy h env t
  (x', env') <- bindIdent h env x
  let change = changeOf x' <> changeOf t'
  return (build change (m, k, valueOr x x', valueOr t t'), env')

substBindersWith ::
  (Handle -> Env -> Ident -> IO (Outcome Ident, Env)) ->
  Handle ->
  Env ->
  [BinderF TM.Type] ->
  IO ([Outcome (BinderF TM.Type)], Env)
substBindersWith bindIdent h env binders =
  case binders of
    [] ->
      return ([], env)
    binder : rest -> do
      (binder', env') <- substBinderWith bindIdent h env binder
      (rest', env'') <- substBindersWith bindIdent h env' rest
      return (binder' : rest', env'')

substLambda ::
  Handle ->
  Env ->
  AttrL.Attr TM.Type ->
  [BinderF TM.Type] ->
  [BinderF TM.Type] ->
  [(BinderF TM.Type, TM.Term)] ->
  TM.Term ->
  IO (Change, AttrL.Attr TM.Type, [BinderF TM.Type], [BinderF TM.Type], [(BinderF TM.Type, TM.Term)], TM.Term)
substLambda h env attr impParams expParams defaultParams e = do
  newLamID <- Gensym.newCount (gensymHandle h)
  (impParams', env1) <- substTypeBinders h env impParams
  (expParams', env2) <- substTermBinders h env1 expParams
  (defaultParams', env3) <- substLetSeq h env2 defaultParams
  codType' <- substTy h env3 (AttrL.codType attr)
  e' <- substTerm h env3 e
  let change = changes impParams' <> changes expParams' <> changeOf defaultParams' <> changeOf codType' <> changeOf e'
  let attr' = attr {AttrL.codType = valueOr (AttrL.codType attr) codType', AttrL.identity = newLamID}
  return (change, attr', values impParams impParams', values expParams expParams', valueOr defaultParams defaultParams', valueOr e e')

substTermBinder :: Handle -> Env -> BinderF TM.Type -> IO (Outcome (BinderF TM.Type), Env)
substTermBinder =
  substBinderWith bindTermIdent

substTermBinders :: Handle -> Env -> [BinderF TM.Type] -> IO ([Outcome (BinderF TM.Type)], Env)
substTermBinders =
  substBindersWith bindTermIdent

substTypeBinders :: Handle -> Env -> [BinderF TM.Type] -> IO ([Outcome (BinderF TM.Type)], Env)
substTypeBinders =
  substBindersWith bindTypeIdent

substLetSeq ::
  Handle ->
  Env ->
  [(BinderF TM.Type, TM.Term)] ->
  IO (Outcome [(BinderF TM.Type, TM.Term)], Env)
substLetSeq h env letSeq =
  case letSeq of
    [] ->
      return (Kept, env)
    (binder, e) : rest -> do
      e' <- substTerm h env e
      (binder', env') <- substTermBinder h env binder
      (rest', env'') <- substLetSeq h env' rest
      let change = changeOf binder' <> changeOf e' <> changeOf rest'
      return (build change ((valueOr binder binder', valueOr e e') : valueOr rest rest'), env'')

substTerm :: Handle -> Env -> TM.Term -> IO (Outcome TM.Term)
substTerm h env term =
  case term of
    m :< TM.Var x ->
      case IntMap.lookup (Ident.toInt x) (termEntries env) of
        Just (TermRenaming x') ->
          return $ altered $ m :< TM.Var x'
        Just (TermValue e) ->
          return $ altered e
        Nothing ->
          case renamedVariable h (termRenaming env) x of
            Just x' -> do
              let change = changeOf x'
              return $ build change $ m :< TM.Var (valueOr x x')
            Nothing ->
              return Kept
    _ :< TM.VarGlobal {} ->
      return Kept
    m :< TM.PiIntro attr impParams expParams defaultParams e -> do
      (change, attr', impParams', expParams', defaultParams', e') <- substLambda h env attr impParams expParams defaultParams e
      return $ build (release env change) $ m :< TM.PiIntro attr' impParams' expParams' defaultParams' e'
    m :< TM.PiElim traceID b e impArgs expArgs defaultArgs -> do
      b' <- CC.traverseTypes (\t -> (,) t <$> substTy h env t) b
      e' <- substTerm h env e
      impArgs' <- mapM (substTy h env) impArgs
      expArgs' <- mapM (substTerm h env) expArgs
      defaultArgs' <- mapM (traverse (\d -> (,) d <$> substTerm h env d)) defaultArgs
      let change = foldMap (changeOf . snd) b' <> changeOf e' <> changes impArgs' <> changes expArgs' <> foldMap (foldMap (changeOf . snd)) defaultArgs'
      let node = TM.PiElim traceID (fmap (uncurry valueOr) b') (valueOr e e') (values impArgs impArgs') (values expArgs expArgs') (map (fmap (uncurry valueOr)) defaultArgs')
      return $ buildTraced h m change node
    m :< TM.DataIntro attr consName dataArgs consImpArgs consArgs -> do
      dataArgs' <- mapM (substTy h env) dataArgs
      consImpArgs' <- mapM (substTy h env) consImpArgs
      consArgs' <- mapM (substTerm h env) consArgs
      let change = changes dataArgs' <> changes consImpArgs' <> changes consArgs'
      return $ build change $ m :< TM.DataIntro attr consName (values dataArgs dataArgs') (values consImpArgs consImpArgs') (values consArgs consArgs')
    m :< TM.DataElim traceID isNoetic oets decisionTree -> do
      let (os, es, ts) = unzip3 oets
      es' <- mapM (substTerm h env) es
      let binders = zipWith (\o t -> (m, VK.normal, o, t)) os ts
      (binders', env') <- substTermBinders h env binders
      decisionTree' <- substTree h env' decisionTree
      let change = release env $ changes es' <> changes binders' <> changeOf decisionTree'
      let binders'' = values binders binders'
      let os' = map getBinderIdent binders''
      let ts' = map getBinderType binders''
      let oets' = zip3 os' (values es es') ts'
      return $ buildTraced h m change $ TM.DataElim traceID isNoetic oets' (valueOr decisionTree decisionTree')
    m :< TM.BoxIntro traceID letSeq e -> do
      (letSeq', env') <- substLetSeq h env letSeq
      e' <- substTerm h env' e
      let change = release env $ changeOf letSeq' <> changeOf e'
      return $ buildTraced h m change $ TM.BoxIntro traceID (valueOr letSeq letSeq') (valueOr e e')
    m :< TM.BoxIntroLift t e -> do
      t' <- substTy h env t
      e' <- substTerm h env e
      let change = changeOf t' <> changeOf e'
      return $ build change $ m :< TM.BoxIntroLift (valueOr t t') (valueOr e e')
    m :< TM.EmbedIntro e -> do
      e' <- substTerm h env e
      let change = changeOf e'
      return $ build change $ m :< TM.EmbedIntro (valueOr e e')
    m :< TM.BoxElim traceID castSeq mxt e1 uncastSeq e2 -> do
      (castSeq', env1) <- substLetSeq h env castSeq
      e1' <- substTerm h env1 e1
      (mxt', env2) <- substTermBinder h env1 mxt
      (uncastSeq', env3) <- substLetSeq h env2 uncastSeq
      e2' <- substTerm h env3 e2
      let change = release env $ changeOf castSeq' <> changeOf e1' <> changeOf mxt' <> changeOf uncastSeq' <> changeOf e2'
      return $ buildTraced h m change $ TM.BoxElim traceID (valueOr castSeq castSeq') (valueOr mxt mxt') (valueOr e1 e1') (valueOr uncastSeq uncastSeq') (valueOr e2 e2')
    m :< TM.CodeIntro codeVariant e -> do
      e' <- substTerm h env e
      let change = changeOf e'
      return $ build change $ m :< TM.CodeIntro codeVariant (valueOr e e')
    m :< TM.CodeElim traceID e -> do
      e' <- substTerm h env e
      let change = changeOf e'
      return $ buildTraced h m change $ TM.CodeElim traceID (valueOr e e')
    m :< TM.TauIntro ty -> do
      ty' <- substTy h env ty
      let change = changeOf ty'
      return $ build change $ m :< TM.TauIntro (valueOr ty ty')
    m :< TM.TauElim traceID (mx, k, x) e1 e2 -> do
      e1' <- substTerm h env e1
      (x', env') <- bindTypeIdent h env x
      e2' <- substTerm h env' e2
      let change = release env $ changeOf x' <> changeOf e1' <> changeOf e2'
      return $ buildTraced h m change $ TM.TauElim traceID (mx, k, valueOr x x') (valueOr e1 e1') (valueOr e2 e2')
    m :< TM.Let mxt e1 e2 -> do
      e1' <- substTerm h env e1
      (mxt', env') <- substTermBinder h env mxt
      e2' <- substTerm h env' e2
      let change = release env $ changeOf mxt' <> changeOf e1' <> changeOf e2'
      return $ build change $ m :< TM.Let (valueOr mxt mxt') (valueOr e1 e1') (valueOr e2 e2')
    m :< TM.LetRec kind attr mxt impParams expParams defaultParams e cont -> do
      (mxt', env') <- substTermBinder h env mxt
      (change, attr', impParams', expParams', defaultParams', e') <- substLambda h env' attr impParams expParams defaultParams e
      cont' <- substTerm h env' cont
      let change' = release env $ changeOf mxt' <> change <> changeOf cont'
      return $ build change' $ m :< TM.LetRec kind attr' (valueOr mxt mxt') impParams' expParams' defaultParams' e' (valueOr cont cont')
    m :< TM.Invoke tropeNames body -> do
      body' <- substTerm h env body
      let change = changeOf body'
      return $ build change $ m :< TM.Invoke tropeNames (valueOr body body')
    _ :< TM.Prim {} ->
      return Kept
    m :< TM.Magic traceID der -> do
      der' <- substMagic h env der
      let change = changeOf der'
      return $ buildTraced h m change $ TM.Magic traceID (valueOr der der')

substTy :: Handle -> Env -> TM.Type -> IO (Outcome TM.Type)
substTy h env ty =
  case ty of
    _ :< TM.Tau ->
      return Kept
    m :< TM.TyVar x ->
      case IntMap.lookup (Ident.toInt x) (typeEntries env) of
        Just (TypeRenaming x') ->
          return $ altered $ m :< TM.TyVar x'
        Just (TypeValue t) ->
          return $ altered t
        Nothing ->
          case renamedVariable h (typeRenaming env) x of
            Just x' -> do
              let change = changeOf x'
              return $ build change $ m :< TM.TyVar (valueOr x x')
            Nothing ->
              return Kept
    _ :< TM.TyVarGlobal {} ->
      return Kept
    m :< TM.TyApp t args -> do
      t' <- substTy h env t
      args' <- mapM (substTy h env) args
      let change = changeOf t' <> changes args'
      return $ build change $ m :< TM.TyApp (valueOr t t') (values args args')
    m :< TM.Pi piKind piAttrs impParams expParams defaultParams t -> do
      (impParams', env1) <- substTypeBinders h env impParams
      (expParams', _) <- substTermBinders h env1 expParams
      (defaultParams', _) <- substTermBinders h env1 defaultParams
      t' <- substTy h env1 t
      let change = release env $ changes impParams' <> changes expParams' <> changes defaultParams' <> changeOf t'
      return $ build change $ m :< TM.Pi piKind piAttrs (values impParams impParams') (values expParams expParams') (values defaultParams defaultParams') (valueOr t t')
    m :< TM.Data attr name es -> do
      es' <- mapM (substTy h env) es
      let change = changes es'
      return $ build change $ m :< TM.Data attr name (values es es')
    m :< TM.Box t -> do
      t' <- substTy h env t
      let change = changeOf t'
      return $ build change $ m :< TM.Box (valueOr t t')
    m :< TM.BoxNoema t -> do
      t' <- substTy h env t
      let change = changeOf t'
      return $ build change $ m :< TM.BoxNoema (valueOr t t')
    m :< TM.Embed t -> do
      t' <- substTy h env t
      let change = changeOf t'
      return $ build change $ m :< TM.Embed (valueOr t t')
    m :< TM.Code attrs t -> do
      t' <- substTy h env t
      let change = changeOf t'
      return $ build change $ m :< TM.Code attrs (valueOr t t')
    _ :< TM.PrimType {} ->
      return Kept
    _ :< TM.Void ->
      return Kept
    _ :< TM.Resource {} ->
      return Kept

substTree ::
  Handle ->
  Env ->
  DT.DecisionTree TM.Type TM.Term ->
  IO (Outcome (DT.DecisionTree TM.Type TM.Term))
substTree h env tree =
  case tree of
    DT.Leaf xs e -> do
      let xs' = map (substLeafVar h env) xs
      e' <- substTerm h env e
      let change = changes xs' <> changeOf e'
      let xs'' = concat $ zipWith (\x x' -> valueOr [x] x') xs xs'
      return $ build change $ DT.Leaf xs'' (valueOr e e')
    DT.Unreachable ->
      return Kept
    DT.Switch (cursorVar, cursor) caseList -> do
      let cursorVar' = substVar h env cursorVar
      cursor' <- substTy h env cursor
      caseList' <- substCaseList h env caseList
      let change = changeOf cursorVar' <> changeOf cursor' <> changeOf caseList'
      return $ build change $ DT.Switch (valueOr cursorVar cursorVar', valueOr cursor cursor') (valueOr caseList caseList')
    DT.Select tag selector cont -> do
      selector' <- substTree h env selector
      (tag', env') <- substTermBinder h env tag
      cont' <- substTree h env' cont
      let change = release env $ changeOf selector' <> changeOf tag' <> changeOf cont'
      return $ build change $ DT.Select (valueOr tag tag') (valueOr selector selector') (valueOr cont cont')

substCaseList ::
  Handle ->
  Env ->
  DT.CaseList TM.Type TM.Term ->
  IO (Outcome (DT.CaseList TM.Type TM.Term))
substCaseList h env (fallbackClause, clauseList) = do
  fallbackClause' <- substTree h env fallbackClause
  clauseList' <- mapM (substCase h env) clauseList
  let change = changeOf fallbackClause' <> changes clauseList'
  return $ build change (valueOr fallbackClause fallbackClause', values clauseList clauseList')

substCase ::
  Handle ->
  Env ->
  DT.Case TM.Type TM.Term ->
  IO (Outcome (DT.Case TM.Type TM.Term))
substCase h env decisionCase = do
  case decisionCase of
    DT.LiteralCase mPat i cont -> do
      cont' <- substTree h env cont
      let change = changeOf cont'
      return $ build change $ DT.LiteralCase mPat i (valueOr cont cont')
    DT.ConsCase record@(DT.ConsCaseRecord {..}) -> do
      let (dataTerms, dataTypes) = unzip dataArgs
      dataTerms' <- mapM (substTy h env) dataTerms
      dataTypes' <- mapM (substTy h env) dataTypes
      (consImpBinders', env') <- substTypeBinders h env consImpBinders
      (consBinders', env'') <- substTermBinders h env' consBinders
      cont' <- substTree h env'' cont
      let binderChange = changes consImpBinders' <> changes consBinders'
      let change = release env $ changes dataTerms' <> changes dataTypes' <> binderChange <> changeOf cont'
      return $
        build change $
          DT.ConsCase
            record
              { DT.dataArgs = zip (values dataTerms dataTerms') (values dataTypes dataTypes'),
                DT.consImpBinders = values consImpBinders consImpBinders',
                DT.consBinders = values consBinders consBinders',
                DT.cont = valueOr cont cont'
              }

substLeafVar :: Handle -> Env -> Ident -> Outcome [Ident]
substLeafVar h env leafVar =
  case IntMap.lookup (Ident.toInt leafVar) (termEntries env) of
    Just (TermRenaming leafVar') ->
      altered [leafVar']
    Just (TermValue _) ->
      altered []
    Nothing ->
      case renamedVariable h (termRenaming env) leafVar of
        Just leafVar' -> do
          let change = changeOf leafVar'
          build change [valueOr leafVar leafVar']
        Nothing ->
          Kept

substVar :: Handle -> Env -> Ident -> Outcome Ident
substVar h env x =
  case IntMap.lookup (Ident.toInt x) (termEntries env) of
    Just (TermRenaming x') ->
      altered x'
    _ ->
      case renamedVariable h (termRenaming env) x of
        Just x' ->
          x'
        Nothing ->
          Kept

substMagic ::
  Handle ->
  Env ->
  M.Magic BLT.BaseLowType TM.Type TM.Term ->
  IO (Outcome (M.Magic BLT.BaseLowType TM.Type TM.Term))
substMagic h env magic =
  case magic of
    M.LowMagic lowMagic -> do
      lowMagic' <- substLowMagic h env lowMagic
      let change = changeOf lowMagic'
      return $ build change $ M.LowMagic (valueOr lowMagic lowMagic')
    M.Calloc sizeType num size -> do
      sizeType' <- substTy h env sizeType
      num' <- substTerm h env num
      size' <- substTerm h env size
      let change = changeOf sizeType' <> changeOf num' <> changeOf size'
      return $ build change $ M.Calloc (valueOr sizeType sizeType') (valueOr num num') (valueOr size size')
    M.Malloc sizeType size -> do
      sizeType' <- substTy h env sizeType
      size' <- substTerm h env size
      let change = changeOf sizeType' <> changeOf size'
      return $ build change $ M.Malloc (valueOr sizeType sizeType') (valueOr size size')
    M.MallocOpaque sizeType size -> do
      sizeType' <- substTy h env sizeType
      size' <- substTerm h env size
      let change = changeOf sizeType' <> changeOf size'
      return $ build change $ M.MallocOpaque (valueOr sizeType sizeType') (valueOr size size')
    M.Realloc sizeType ptr size -> do
      sizeType' <- substTy h env sizeType
      ptr' <- substTerm h env ptr
      size' <- substTerm h env size
      let change = changeOf sizeType' <> changeOf ptr' <> changeOf size'
      return $ build change $ M.Realloc (valueOr sizeType sizeType') (valueOr ptr ptr') (valueOr size size')
    M.Free unitType ptr -> do
      unitType' <- substTy h env unitType
      ptr' <- substTerm h env ptr
      let change = changeOf unitType' <> changeOf ptr'
      return $ build change $ M.Free (valueOr unitType unitType') (valueOr ptr ptr')
    M.InspectType mid typeValueExpr e -> do
      typeValueExpr' <- substTy h env typeValueExpr
      e' <- substTy h env e
      let change = changeOf typeValueExpr' <> changeOf e'
      return $ build change $ M.InspectType mid (valueOr typeValueExpr typeValueExpr') (valueOr e e')
    M.EqType moduleID typeExpr1 typeExpr2 -> do
      typeExpr1' <- substTy h env typeExpr1
      typeExpr2' <- substTy h env typeExpr2
      let change = changeOf typeExpr1' <> changeOf typeExpr2'
      return $ build change $ M.EqType moduleID (valueOr typeExpr1 typeExpr1') (valueOr typeExpr2 typeExpr2')
    M.ShowType typeExpr -> do
      typeExpr' <- substTy h env typeExpr
      let change = changeOf typeExpr'
      return $ build change $ M.ShowType (valueOr typeExpr typeExpr')
    M.TextCons rune text -> do
      rune' <- substTerm h env rune
      text' <- substTerm h env text
      let change = changeOf rune' <> changeOf text'
      return $ build change $ M.TextCons (valueOr rune rune') (valueOr text text')
    M.TextUncons mid text -> do
      text' <- substTerm h env text
      let change = changeOf text'
      return $ build change $ M.TextUncons mid (valueOr text text')
    M.MakeSwitch mid key fallback clauses -> do
      key' <- substTerm h env key
      fallback' <- substTerm h env fallback
      clauses' <- substTerm h env clauses
      let change = changeOf key' <> changeOf fallback' <> changeOf clauses'
      return $ build change $ M.MakeSwitch mid (valueOr key key') (valueOr fallback fallback') (valueOr clauses clauses')
    M.FreeVariables mid code -> do
      code' <- substTerm h env code
      let change = changeOf code'
      return $ build change $ M.FreeVariables mid (valueOr code code')
    M.CompileError msg -> do
      msg' <- substTerm h env msg
      let change = changeOf msg'
      return $ build change $ M.CompileError (valueOr msg msg')
    M.GetOriginFileName ->
      return Kept
    M.GetOriginLine ->
      return Kept
    M.GetOriginColumn ->
      return Kept

substLowMagic ::
  Handle ->
  Env ->
  LM.LowMagic BLT.BaseLowType TM.Type TM.Term ->
  IO (Outcome (LM.LowMagic BLT.BaseLowType TM.Type TM.Term))
substLowMagic h env lowMagic =
  case lowMagic of
    LM.Cast from to value -> do
      from' <- substTy h env from
      to' <- substTy h env to
      value' <- substTerm h env value
      let change = changeOf from' <> changeOf to' <> changeOf value'
      return $ build change $ LM.Cast (valueOr from from') (valueOr to to') (valueOr value value')
    LM.Store t unit value pointer -> do
      value' <- substTerm h env value
      pointer' <- substTerm h env pointer
      let change = changeOf value' <> changeOf pointer'
      return $ build change $ LM.Store t unit (valueOr value value') (valueOr pointer pointer')
    LM.Load t pointer -> do
      pointer' <- substTerm h env pointer
      let change = changeOf pointer'
      return $ build change $ LM.Load t (valueOr pointer pointer')
    LM.Shift pointer offset -> do
      pointer' <- substTerm h env pointer
      offset' <- substTerm h env offset
      let change = changeOf pointer' <> changeOf offset'
      return $ build change $ LM.Shift (valueOr pointer pointer') (valueOr offset offset')
    LM.Alloca t size -> do
      size' <- substTerm h env size
      let change = changeOf size'
      return $ build change $ LM.Alloca t (valueOr size size')
    LM.External domList cod extFunName args varArgs -> do
      args' <- mapM (substTerm h env) args
      let (varArgTerms, varArgTypes) = unzip varArgs
      varArgTerms' <- mapM (substTerm h env) varArgTerms
      let change = changes args' <> changes varArgTerms'
      let varArgs' = zip (values varArgTerms varArgTerms') varArgTypes
      return $ build change $ LM.External domList cod extFunName (values args args') varArgs'
    LM.Global {} ->
      return Kept
    LM.OpaqueValue e -> do
      e' <- substTerm h env e
      let change = changeOf e'
      return $ build change $ LM.OpaqueValue (valueOr e e')
    LM.CallType func arg1 arg2 arg3 -> do
      func' <- substTerm h env func
      arg1' <- substTerm h env arg1
      arg2' <- substTerm h env arg2
      arg3' <- substTerm h env arg3
      let change = changeOf func' <> changeOf arg1' <> changeOf arg2' <> changeOf arg3'
      return $ build change $ LM.CallType (valueOr func func') (valueOr arg1 arg1') (valueOr arg2 arg2') (valueOr arg3 arg3')
