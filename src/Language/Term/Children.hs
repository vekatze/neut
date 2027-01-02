module Language.Term.Children
  ( termChildren,
    globalNames,
  )
where

import Control.Comonad.Cofree
import Data.Foldable (toList)
import Language.Common.DecisionTree qualified as DT
import Language.Common.DefiniteDescription qualified as DD
import Language.Term.Term qualified as TM

termChildren :: TM.TermF TM.Term -> [TM.Term]
termChildren node = do
  case node of
    TM.Var {} ->
      []
    TM.VarGlobal {} ->
      []
    TM.PiIntro _ _ _ defaultParams body ->
      map snd defaultParams ++ [body]
    TM.PiElim _ _ callee _ args defaults ->
      callee : args ++ foldMap toList defaults
    TM.DataIntro _ _ _ _ args ->
      args
    TM.DataElim _ _ oets tree ->
      map (\(_, e, _) -> e) oets ++ decisionTreeTerms tree
    TM.BoxIntro _ letSeq body ->
      map snd letSeq ++ [body]
    TM.BoxIntroLift _ child ->
      [child]
    TM.EmbedIntro child ->
      [child]
    TM.BoxElim _ castSeq _ value uncastSeq body ->
      map snd castSeq ++ [value] ++ map snd uncastSeq ++ [body]
    TM.CodeIntro _ body ->
      [body]
    TM.CodeElim _ body ->
      [body]
    TM.TauIntro _ ->
      []
    TM.TauElim _ _ value body ->
      [value, body]
    TM.Let _ value body ->
      [value, body]
    TM.LetRec _ _ _ _ _ defaultParams body cont ->
      map snd defaultParams ++ [body, cont]
    TM.Invoke _ body ->
      [body]
    TM.Prim _ ->
      []
    TM.Magic _ magic ->
      toList magic

globalNames :: TM.Term -> [DD.DefiniteDescription]
globalNames (_ :< node) =
  case node of
    TM.VarGlobal _ dd ->
      [dd]
    _ ->
      concatMap globalNames $ termChildren node

decisionTreeTerms :: DT.DecisionTree t TM.Term -> [TM.Term]
decisionTreeTerms tree = do
  case tree of
    DT.Leaf _ body ->
      [body]
    DT.Unreachable ->
      []
    DT.Switch _ (fallback, cases) ->
      decisionTreeTerms fallback ++ foldMap caseTerms cases
    DT.Select _ selector cont ->
      decisionTreeTerms selector ++ decisionTreeTerms cont

caseTerms :: DT.Case t TM.Term -> [TM.Term]
caseTerms decisionCase = do
  case decisionCase of
    DT.LiteralCase _ _ cont ->
      decisionTreeTerms cont
    DT.ConsCase record ->
      decisionTreeTerms $ DT.cont record
