module Language.Term.FreeVars (freeVars, freeVarsType, freeVarsLocalDef) where

import Control.Comonad.Cofree
import Data.Maybe
import Data.Set qualified as S
import Language.Common.BaseLowType qualified as BLT
import Language.Common.Binder
import Language.Common.CallConv qualified as CC
import Language.Common.DecisionTree qualified as DT
import Language.Common.Ident
import Language.Common.LowMagic qualified as LM
import Language.Common.Magic qualified as M
import Language.Common.VarKind qualified as VK
import Language.Term.Term qualified as TM

freeVars :: TM.Term -> S.Set Ident
freeVars term =
  case term of
    _ :< TM.Var x ->
      S.singleton x
    _ :< TM.VarGlobal {} ->
      S.empty
    _ :< TM.PiIntro _ impParams expParams defaultParams e ->
      freeVarsLambda impParams expParams defaultParams e
    _ :< TM.PiElim _ conv e impArgs expArgs defaultArgs -> do
      let xs = freeVars e
      let ys0 = S.unions $ map freeVarsType (CC.types conv)
      let ys1 = S.unions $ map freeVarsType impArgs
      let ys2 = S.unions $ map freeVars expArgs
      let ys3 = S.unions $ map freeVars (catMaybes defaultArgs)
      S.unions [xs, ys0, ys1, ys2, ys3]
    _ :< TM.DataIntro _ _ dataArgs consImpArgs consArgs -> do
      let xs1 = S.unions $ map freeVarsType (dataArgs ++ consImpArgs)
      let xs2 = S.unions $ map freeVars consArgs
      S.union xs1 xs2
    m :< TM.DataElim _ _ oets decisionTree -> do
      let (os, es, ts) = unzip3 oets
      let xs1 = S.unions $ map freeVars es
      let binder = zipWith (\o t -> (m, VK.normal, o, t)) os ts
      let xs2 = freeVarsBinderType binder (freeVarsDecisionTree decisionTree)
      S.union xs1 xs2
    _ :< TM.BoxIntro _ letSeq e -> do
      let (xts, es) = unzip letSeq
      freeVarsBinderType xts (S.unions $ map freeVars (e : es))
    _ :< TM.BoxIntroLift t e ->
      S.union (freeVarsType t) (freeVars e)
    _ :< TM.EmbedIntro e ->
      freeVars e
    _ :< TM.BoxElim _ castSeq mxt e1 uncastSeq e2 -> do
      let (xts, es) = unzip $ castSeq ++ [(mxt, e1)] ++ uncastSeq
      freeVarsBinderType xts (S.unions $ map freeVars $ es ++ [e2])
    _ :< TM.CodeIntro _ e ->
      freeVars e
    _ :< TM.CodeElim _ e ->
      freeVars e
    _ :< TM.TauIntro ty ->
      freeVarsType ty
    _ :< TM.TauElim _ (_, _, x) e1 e2 ->
      S.union (freeVars e1) (S.delete x (freeVars e2))
    _ :< TM.Let mxt e1 e2 -> do
      let set1 = freeVars e1
      let set2 = freeVarsBinderType [mxt] (freeVars e2)
      S.union set1 set2
    _ :< TM.LetRec _ _ mxt impParams expParams defaultParams e cont ->
      freeVarsBinderType [mxt] $ S.union (freeVarsLambda impParams expParams defaultParams e) (freeVars cont)
    _ :< TM.Invoke _ body ->
      freeVars body
    _ :< TM.Prim prim ->
      foldMap freeVarsType prim
    _ :< TM.Magic _ der ->
      freeVarsMagic der

freeVarsType :: TM.Type -> S.Set Ident
freeVarsType ty =
  case ty of
    _ :< TM.Tau ->
      S.empty
    _ :< TM.TyVar x ->
      S.singleton x
    _ :< TM.TyVarGlobal {} ->
      S.empty
    _ :< TM.TyApp t args ->
      S.unions $ freeVarsType t : map freeVarsType args
    _ :< TM.Pi _ _ impParams expParams defaultParams t ->
      freeVarsBinderType impParams $ S.unions $ map freeVarsType $ t : map getBinderType (expParams ++ defaultParams)
    _ :< TM.Data _ _ es ->
      S.unions $ map freeVarsType es
    _ :< TM.Box t ->
      freeVarsType t
    _ :< TM.BoxNoema t ->
      freeVarsType t
    _ :< TM.Embed t ->
      freeVarsType t
    _ :< TM.Code _ t ->
      freeVarsType t
    _ :< TM.PrimType {} ->
      S.empty
    _ :< TM.Void ->
      S.empty
    _ :< TM.Resource _ _ -> do
      S.empty

freeVarsLocalDef :: BinderF TM.Type -> [BinderF TM.Type] -> [BinderF TM.Type] -> [(BinderF TM.Type, TM.Term)] -> TM.Term -> S.Set Ident
freeVarsLocalDef mxt impParams expParams defaultParams e =
  freeVarsBinderType [mxt] $ freeVarsLambda impParams expParams defaultParams e

freeVarsLambda :: [BinderF TM.Type] -> [BinderF TM.Type] -> [(BinderF TM.Type, TM.Term)] -> TM.Term -> S.Set Ident
freeVarsLambda impParams expParams defaultParams e =
  freeVarsBinderType (impParams ++ expParams) $ freeVarsDefaultParams defaultParams (freeVars e)

freeVarsDefaultParams :: [(BinderF TM.Type, TM.Term)] -> S.Set Ident -> S.Set Ident
freeVarsDefaultParams defaultParams zs =
  case defaultParams of
    [] ->
      zs
    (binder, value) : rest ->
      S.union (freeVars value) (freeVarsBinderType [binder] (freeVarsDefaultParams rest zs))

freeVarsBinderType :: [BinderF TM.Type] -> S.Set Ident -> S.Set Ident
freeVarsBinderType binder zs =
  case binder of
    [] ->
      zs
    ((_, _, x, t) : xts) -> do
      let hs1 = freeVarsType t
      let hs2 = freeVarsBinderType xts zs
      S.union hs1 $ S.filter (/= x) hs2

freeVarsDecisionTree :: DT.DecisionTree TM.Type TM.Term -> S.Set Ident
freeVarsDecisionTree tree =
  case tree of
    DT.Leaf _ e ->
      freeVars e
    DT.Unreachable ->
      S.empty
    DT.Switch (_, cursor) caseList ->
      S.union (freeVarsType cursor) (freeVarsCaseList caseList)
    DT.Select tag selector cont ->
      S.union (freeVarsDecisionTree selector) (freeVarsBinderType [tag] (freeVarsDecisionTree cont))

freeVarsCaseList :: DT.CaseList TM.Type TM.Term -> S.Set Ident
freeVarsCaseList (fallbackClause, clauseList) = do
  let xs1 = freeVarsDecisionTree fallbackClause
  let xs2 = S.unions $ map freeVarsCase clauseList
  S.union xs1 xs2

freeVarsCase :: DT.Case TM.Type TM.Term -> S.Set Ident
freeVarsCase decisionCase = do
  case decisionCase of
    DT.LiteralCase _ _ cont -> do
      freeVarsDecisionTree cont
    DT.ConsCase (DT.ConsCaseRecord {..}) -> do
      let (dataTerms, dataTypes) = unzip dataArgs
      let binderFreeVars = freeVarsBinderType (consImpBinders ++ consBinders) (freeVarsDecisionTree cont)
      S.unions $ binderFreeVars : map freeVarsType dataTerms ++ map freeVarsType dataTypes

freeVarsMagic :: M.Magic BLT.BaseLowType TM.Type TM.Term -> S.Set Ident
freeVarsMagic magic =
  case magic of
    M.LowMagic lowMagic ->
      freeVarsLowMagic lowMagic
    M.Calloc sizeType num size ->
      S.unions [freeVarsType sizeType, freeVars num, freeVars size]
    M.Malloc sizeType size ->
      S.union (freeVarsType sizeType) (freeVars size)
    M.MallocOpaque sizeType size ->
      S.union (freeVarsType sizeType) (freeVars size)
    M.Realloc sizeType ptr size ->
      S.unions [freeVarsType sizeType, freeVars ptr, freeVars size]
    M.Free unitType ptr ->
      S.union (freeVarsType unitType) (freeVars ptr)
    M.InspectType _ typeValueExpr e ->
      S.union (freeVarsType typeValueExpr) (freeVarsType e)
    M.EqType _ typeExpr1 typeExpr2 ->
      S.union (freeVarsType typeExpr1) (freeVarsType typeExpr2)
    M.ShowType typeExpr ->
      freeVarsType typeExpr
    M.TextCons rune text ->
      S.union (freeVars rune) (freeVars text)
    M.TextUncons _ text ->
      freeVars text
    M.MakeSwitch _ key fallback clauses ->
      S.unions [freeVars key, freeVars fallback, freeVars clauses]
    M.FreeVariables _ code ->
      freeVars code
    M.CompileError msg ->
      freeVars msg
    M.GetOriginFileName ->
      S.empty
    M.GetOriginLine ->
      S.empty
    M.GetOriginColumn ->
      S.empty

freeVarsLowMagic :: LM.LowMagic BLT.BaseLowType TM.Type TM.Term -> S.Set Ident
freeVarsLowMagic lowMagic =
  case lowMagic of
    LM.Cast from to value ->
      S.unions [freeVarsType from, freeVarsType to, freeVars value]
    LM.Store _ _ value pointer ->
      S.unions [freeVars value, freeVars pointer]
    LM.Load _ pointer ->
      freeVars pointer
    LM.Shift pointer offset ->
      S.union (freeVars pointer) (freeVars offset)
    LM.Alloca _ size ->
      freeVars size
    LM.External _ _ _ args varArgs -> do
      let argVars = S.unions $ map freeVars args
      let varArgVars = S.unions $ map (\(arg, _) -> freeVars arg) varArgs
      S.unions [argVars, varArgVars]
    LM.Global {} ->
      S.empty
    LM.OpaqueValue e ->
      freeVars e
    LM.CallType func arg1 arg2 arg3 ->
      S.unions [freeVars func, freeVars arg1, freeVars arg2, freeVars arg3]
