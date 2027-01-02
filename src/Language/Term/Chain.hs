module Language.Term.Chain
  ( ChainEnv (..),
    chainOf,
    chainOfLocalDef,
    chainOfDecisionTree,
    chainOfCaseWithoutCont,
    nubFreeVariables,
  )
where

import Control.Comonad.Cofree
import Data.Containers.ListUtils qualified as ListUtils
import Data.IntMap qualified as IntMap
import Data.Maybe
import Data.Text qualified as T
import Language.Common.Binder
import Language.Common.CallConv qualified as CC
import Language.Common.DecisionTree qualified as DT
import Language.Common.Ident
import Language.Common.Ident.Reify qualified as Ident
import Language.Common.VarKind qualified as VK
import Language.Term.Term qualified as TM
import Logger.Hint

data ChainEnv = ChainEnv
  { typeEnv :: TM.TypeEnv,
    lookupLocalFunction :: Ident -> Maybe [BinderF TM.Type]
  }

insertBinder :: BinderF TM.Type -> ChainEnv -> ChainEnv
insertBinder mxt tenv =
  tenv {typeEnv = TM.insTypeEnv [mxt] (typeEnv tenv)}

chainOf :: ChainEnv -> [TM.Term] -> [BinderF TM.Type]
chainOf tenv term =
  nubFreeVariables $ concatMap (chainOf' tenv) term

chainOf' :: ChainEnv -> TM.Term -> [BinderF TM.Type]
chainOf' tenv term =
  case term of
    m :< TM.Var x -> do
      chainOfVar tenv m x
    _ :< TM.VarGlobal {} ->
      []
    _ :< TM.PiIntro _ impParams expParams defaultParams e -> do
      chainOfBinder tenv (impParams ++ expParams) [TM.fromLetSeq defaultParams e]
    _ :< TM.PiElim _ conv e impArgs expArgs defaultArgs -> do
      let xs1 = chainOf' tenv e
      let xs0 = concatMap (chainOfType tenv) (CC.types conv)
      let xs2 = concatMap (chainOfType tenv) impArgs
      let xs3 = concatMap (chainOf' tenv) expArgs
      let xs4 = concatMap (chainOf' tenv) (catMaybes defaultArgs)
      xs0 ++ xs1 ++ xs2 ++ xs3 ++ xs4
    _ :< TM.DataIntro _ _ dataArgs consImpArgs consArgs -> do
      concatMap (chainOfType tenv) (dataArgs ++ consImpArgs) ++ concatMap (chainOf' tenv) consArgs
    m :< TM.DataElim _ _ xets tree -> do
      let (xs, es, ts) = unzip3 xets
      let xs1 = concatMap (chainOf' tenv) es
      let mxts = zipWith (\x t -> (m, VK.normal, x, t)) xs ts
      let xs2 = chainOfDecisionTree' tenv m mxts tree
      xs1 ++ xs2
    _ :< TM.BoxIntro _ letSeq e -> do
      let (xts, es) = unzip letSeq
      chainOfBinder tenv xts (e : es)
    _ :< TM.BoxIntroLift t e ->
      chainOfType tenv t ++ chainOf' tenv e
    _ :< TM.EmbedIntro e ->
      chainOf' tenv e
    _ :< TM.BoxElim _ castSeq mxt e1 uncastSeq e2 -> do
      let (xts, es) = unzip $ castSeq ++ [(mxt, e1)] ++ uncastSeq
      chainOfBinder tenv xts (es ++ [e2])
    _ :< TM.CodeIntro _ e ->
      chainOf' tenv e
    _ :< TM.CodeElim _ e ->
      chainOf' tenv e
    _ :< TM.TauIntro ty ->
      chainOfType tenv ty
    _ :< TM.TauElim _ (mx, _, x) e1 e2 -> do
      let xs1 = chainOf' tenv e1
      let mxt = (mx, VK.normal, x, mx :< TM.Tau)
      let xs2 = chainOfBinder tenv [mxt] [e2]
      xs1 ++ xs2
    _ :< TM.Let mxt e1 e2 -> do
      let xs1 = chainOf' tenv e1
      let xs2 = chainOfBinder tenv [mxt] [e2]
      xs1 ++ xs2
    m :< TM.LetRec _ attr mxt impParams expParams defaultParams e cont ->
      chainOfBinder tenv [mxt] [m :< TM.PiIntro attr impParams expParams defaultParams e, cont]
    _ :< TM.Invoke _ body ->
      chainOf' tenv body
    _ :< TM.Prim _ ->
      []
    _ :< TM.Magic _ der ->
      foldMap (chainOf' tenv) der

chainOfLocalDef :: ChainEnv -> BinderF TM.Type -> TM.Term -> [BinderF TM.Type]
chainOfLocalDef tenv mxt lam =
  nubFreeVariables $ chainOfBinder tenv [mxt] [lam]

chainOfType :: ChainEnv -> TM.Type -> [BinderF TM.Type]
chainOfType tenv ty =
  case ty of
    _ :< TM.Tau ->
      []
    m :< TM.TyVar x -> do
      chainOfVar tenv m x
    _ :< TM.TyVarGlobal {} ->
      []
    _ :< TM.TyApp t args ->
      concatMap (chainOfType tenv) (t : args)
    _ :< TM.Pi _ _ impParams expParams defaultParams t -> do
      chainOfTypeBinder tenv impParams $ map getBinderType (expParams ++ defaultParams) ++ [t]
    _ :< TM.Data _ _ es ->
      concatMap (chainOfType tenv) es
    _ :< TM.Box t ->
      chainOfType tenv t
    _ :< TM.BoxNoema t ->
      chainOfType tenv t
    _ :< TM.Embed t ->
      chainOfType tenv t
    _ :< TM.Code _ t ->
      chainOfType tenv t
    _ :< TM.PrimType {} ->
      []
    _ :< TM.Void ->
      []
    _ :< TM.Resource _ _ -> do
      []

chainOfBinder :: ChainEnv -> [BinderF TM.Type] -> [TM.Term] -> [BinderF TM.Type]
chainOfBinder tenv binder es =
  chainOfBinder' tenv binder $ \tenv' -> concatMap (chainOf' tenv') es

chainOfBinder' :: ChainEnv -> [BinderF TM.Type] -> (ChainEnv -> [BinderF TM.Type]) -> [BinderF TM.Type]
chainOfBinder' tenv mxts f =
  case mxts of
    [] ->
      f tenv
    (mxt@(_, _, x, t) : xts) -> do
      let hs1 = chainOfType tenv t
      let hs2 = chainOfBinder' (insertBinder mxt tenv) xts f
      hs1 ++ filter (\(_, _, y, _) -> y /= x) hs2

chainOfTypeBinder :: ChainEnv -> [BinderF TM.Type] -> [TM.Type] -> [BinderF TM.Type]
chainOfTypeBinder tenv binder ts =
  chainOfBinder' tenv binder $ \tenv' -> concatMap (chainOfType tenv') ts

chainOfDecisionTree :: ChainEnv -> Hint -> DT.DecisionTree TM.Type TM.Term -> [BinderF TM.Type]
chainOfDecisionTree tenv m tree =
  case tree of
    DT.Leaf xs e -> do
      concatMap (chainOfVar tenv m) xs ++ chainOf' tenv e
    DT.Unreachable ->
      []
    DT.Switch (cursor, _) caseList ->
      -- the cursor must be treated as an immediate
      (m, VK.normal, cursor, m :< TM.Tau) : chainOfCaseList tenv m caseList
    DT.Select tag selector cont ->
      chainOfDecisionTree tenv m selector ++ chainOfDecisionTree' tenv m [tag] cont

chainOfDecisionTree' :: ChainEnv -> Hint -> [BinderF TM.Type] -> DT.DecisionTree TM.Type TM.Term -> [BinderF TM.Type]
chainOfDecisionTree' tenv m xts tree =
  chainOfBinder' tenv xts $ \tenv' -> chainOfDecisionTree tenv' m tree

chainOfCaseList :: ChainEnv -> Hint -> DT.CaseList TM.Type TM.Term -> [BinderF TM.Type]
chainOfCaseList tenv m (fallbackClause, clauseList) = do
  let xs1 = chainOfDecisionTree tenv m fallbackClause
  let xs2 = concatMap (chainOfCase tenv m) clauseList
  xs1 ++ xs2

chainOfCase :: ChainEnv -> Hint -> DT.Case TM.Type TM.Term -> [BinderF TM.Type]
chainOfCase tenv m decisionCase = do
  case decisionCase of
    DT.LiteralCase _ _ cont -> do
      chainOfDecisionTree' tenv m [] cont
    DT.ConsCase (DT.ConsCaseRecord {..}) -> do
      let (dataTerms, dataTypes) = unzip dataArgs
      let xs1 = concatMap (chainOfType tenv) dataTerms
      let xs2 = concatMap (chainOfType tenv) dataTypes
      let xs3 = chainOfDecisionTree' tenv m (consImpBinders ++ consBinders) cont
      xs1 ++ xs2 ++ xs3

chainOfCaseWithoutCont :: ChainEnv -> DT.Case TM.Type TM.Term -> [BinderF TM.Type]
chainOfCaseWithoutCont tenv decisionCase = do
  case decisionCase of
    DT.LiteralCase mPat _ cont -> do
      chainOfDecisionTree' tenv mPat [] cont
    DT.ConsCase (DT.ConsCaseRecord {..}) -> do
      let (dataTerms, dataTypes) = unzip dataArgs
      let xs1 = concatMap (chainOfType tenv) dataTerms
      let xs2 = concatMap (chainOfType tenv) dataTypes
      xs1 ++ xs2

nubFreeVariables :: [BinderF TM.Type] -> [BinderF TM.Type]
nubFreeVariables =
  ListUtils.nubOrdOn getBinderIdent

chainOfVar :: ChainEnv -> Hint -> Ident -> [BinderF TM.Type]
chainOfVar tenv m x = do
  case lookupLocalFunction tenv x of
    Just chain ->
      chain
    Nothing ->
      case IntMap.lookup (Ident.toInt x) (typeEnv tenv) of
        Just t -> do
          let xts = chainOfType tenv t
          xts ++ [(m, VK.normal, x, t)]
        Nothing ->
          error $ T.unpack $ "[critical] chainOfVar: " <> Ident.toText' x <> "\n" <> T.pack (showFilePos m)
