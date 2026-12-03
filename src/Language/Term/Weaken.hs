module Language.Term.Weaken
  ( weaken,
    weakenType,
    weakenTypeBinder,
    weakenStmt,
    weakenDecisionTree,
  )
where

import Control.Comonad.Cofree
import Data.Bifunctor
import Language.Common.Attr.Lam qualified as AttrL
import Language.Common.BaseLowType qualified as BLT
import Language.Common.Binder
import Language.Common.CallConv qualified as CC
import Language.Common.CallConvSpec qualified as CCS
import Language.Common.DataInfo qualified as DI
import Language.Common.DecisionTree qualified as DT
import Language.Common.DefaultArgs qualified as DefaultArgs
import Language.Common.ExactFloat (doubleToExactFloat)
import Language.Common.Foreign qualified as F
import Language.Common.ImpArgs qualified as ImpArgs
import Language.Common.LamKind qualified as LK
import Language.Common.LowMagic qualified as LM
import Language.Common.Magic qualified as M
import Language.Common.StmtKind
import Language.Term.PrimValue qualified as PV
import Language.Term.Stmt
import Language.Term.Term qualified as TM
import Language.WeakTerm.WeakPrimValue qualified as WPV
import Language.WeakTerm.WeakStmt
import Language.WeakTerm.WeakTerm qualified as WT
import Logger.Hint

weakenStmt :: Stmt -> WeakStmt
weakenStmt stmt = do
  case stmt of
    StmtDefineTerm isConstLike isDestinationPassing stmtKind (SavedHint m) name impParams expParams defaultParams codType e -> do
      let stmtKind' = weakenStmtKindTerm stmtKind
      let impParams' = map weakenTypeBinder impParams
      let expParams' = map weakenTypeBinder expParams
      let defaultParams' = map (bimap weakenTypeBinder weaken) defaultParams
      let codType' = weakenType codType
      let e' = weaken e
      WeakStmtDefineTerm isConstLike isDestinationPassing stmtKind' m name impParams' expParams' defaultParams' codType' e'
    StmtDefineType isConstLike stmtKind (SavedHint m) name impParams expParams defaultParams codType body -> do
      let stmtKind' = weakenStmtKindType stmtKind
      let impParams' = map weakenTypeBinder impParams
      let expParams' = map weakenTypeBinder expParams
      let defaultParams' = map (bimap weakenTypeBinder weaken) defaultParams
      let codType' = weakenType codType
      let body' = weakenType body
      WeakStmtDefineType isConstLike stmtKind' m name impParams' expParams' defaultParams' codType' body'
    StmtDefineResource (SavedHint m) isActual name resourceID unitType discarder copier resourceSize -> do
      let discarder' = weaken discarder
      let copier' = weaken copier
      let resourceSize' = weaken resourceSize
      let unitType' = weakenType unitType
      WeakStmtDefineResource m isActual name resourceID unitType' discarder' copier' resourceSize'
    StmtTrope (SavedHint m) name tropeEntryList -> do
      WeakStmtTrope m name $ map weakenTropeEntry tropeEntryList
    StmtRule kind (SavedHint m) name -> do
      WeakStmtRule kind m name
    StmtForeign foreignList ->
      WeakStmtForeign $ map weakenForeign foreignList
    StmtExpose exportList ->
      WeakStmtExpose $ map (\(SavedHint m, dd, extName, _) -> (m, dd, extName)) exportList
    StmtNamespace (SavedHint m) dd ->
      WeakStmtNamespace m dd

weakenTropeEntry :: TropeEntry -> WeakTropeEntry
weakenTropeEntry tropeEntry = do
  let SavedHint m = tropeEntryHint tropeEntry
  WeakTropeEntry
    { weakTropeEntryHint = m,
      weakTropeEntryTargetName = tropeEntryTargetName tropeEntry,
      weakTropeEntryTargetArgs = map weakenType $ tropeEntryTargetArgs tropeEntry,
      weakTropeEntryExpParams = map weakenTypeBinder $ tropeEntryExpParams tropeEntry,
      weakTropeEntryDefaultParams = map weakenTypeBinder $ tropeEntryDefaultParams tropeEntry,
      weakTropeEntryIsDestinationPassing = tropeEntryIsDestinationPassing tropeEntry,
      weakTropeEntryCodType = weakenType $ tropeEntryCodType tropeEntry,
      weakTropeEntryBody = weaken $ tropeEntryBody tropeEntry,
      weakTropeEntryHelperName = tropeEntryHelperName tropeEntry
    }

weaken :: TM.Term -> WT.WeakTerm
weaken term =
  case term of
    m :< TM.Var x ->
      m :< WT.Var x
    m :< TM.VarGlobal g arity ->
      m :< WT.VarGlobal g arity
    m :< TM.PiIntro attr impParams expParams defaultParams e -> do
      let attr' = weakenAttr attr
      let impParams' = map weakenTypeBinder impParams
      let expParams' = map weakenTypeBinder expParams
      let defaultParams' = map (bimap weakenTypeBinder weaken) defaultParams
      let e' = weaken e
      m :< WT.PiIntro attr' impParams' expParams' defaultParams' e'
    m :< TM.PiElim _ b e impArgs expArgs defaultArgs -> do
      let spec = CCS.Resolved $ CC.mapTypes weakenType b
      let e' = weaken e
      let impArgs' = ImpArgs.FullySpecified $ map weakenType impArgs
      let expArgs' = map weaken expArgs
      let defaultArgs' = map (fmap weaken) defaultArgs
      m :< WT.PiElim spec e' impArgs' expArgs' (DefaultArgs.Aligned defaultArgs')
    m :< TM.DataIntro attr consName dataArgs consImpArgs consArgs -> do
      let dataArgs' = map weakenType dataArgs
      let consImpArgs' = map weakenType consImpArgs
      let consArgs' = map weaken consArgs
      m :< WT.DataIntro attr consName dataArgs' consImpArgs' consArgs'
    m :< TM.DataElim _ isNoetic oets tree -> do
      let (os, es, ts) = unzip3 oets
      let es' = map weaken es
      let ts' = map weakenType ts
      let tree' = weakenDecisionTree tree
      m :< WT.DataElim isNoetic (zip3 os es' ts') tree'
    m :< TM.BoxIntro _ letSeq e -> do
      m :< WT.BoxIntro (map weakenLet letSeq) (weaken e)
    m :< TM.BoxIntroLift t e ->
      m :< WT.BoxIntroLift (Just $ weakenType t) (weaken e)
    m :< TM.EmbedIntro e ->
      m :< WT.EmbedIntro (weaken e)
    m :< TM.BoxElim _ castSeq mxt e1 uncastSeq e2 -> do
      let castSeq' = map weakenLet castSeq
      let (mxt', e1') = weakenLet (mxt, e1)
      let uncastSeq' = map weakenLet uncastSeq
      let e2' = weaken e2
      m :< WT.BoxElim castSeq' mxt' e1' uncastSeq' e2'
    m :< TM.CodeIntro codeVariant e ->
      m :< WT.CodeIntro codeVariant (weaken e)
    m :< TM.CodeElim _ e ->
      m :< WT.CodeElim (weaken e)
    m :< TM.TauIntro ty ->
      m :< WT.TauIntro (weakenType ty)
    m :< TM.TauElim _ mx e1 e2 ->
      m :< WT.TauElim mx (weaken e1) (weaken e2)
    m :< TM.Let mxt e1 e2 ->
      m :< WT.Let (weakenTypeBinder mxt) (weaken e1) (weaken e2)
    m :< TM.Invoke tropeNames body ->
      m :< WT.Invoke tropeNames (weaken body)
    m :< TM.Prim prim ->
      m :< WT.Prim (weakenPrimValue prim)
    m :< TM.Magic _ magic -> do
      m :< WT.Magic (weakenMagic m magic)

weakenType :: TM.Type -> WT.WeakType
weakenType ty =
  case ty of
    m :< TM.Tau ->
      m :< WT.Tau
    m :< TM.TyVar x ->
      m :< WT.TyVar x
    m :< TM.TyVarGlobal g arity ->
      m :< WT.TyVarGlobal g arity
    m :< TM.TyApp t args ->
      m :< WT.TyApp (weakenType t) (map weakenType args)
    m :< TM.Pi piKind impParams expParams defaultParams t -> do
      let impParams' = map weakenTypeBinder impParams
      let expParams' = map weakenTypeBinder expParams
      let defaultParams' = map weakenTypeBinder defaultParams
      m :< WT.Pi piKind impParams' expParams' defaultParams' (weakenType t)
    m :< TM.Data attr name es -> do
      let es' = map weakenType es
      m :< WT.Data attr name es'
    m :< TM.Box t ->
      m :< WT.Box (weakenType t)
    m :< TM.BoxNoema t ->
      m :< WT.BoxNoema (weakenType t)
    m :< TM.Embed t ->
      m :< WT.Embed (weakenType t)
    m :< TM.Code t ->
      m :< WT.Code (weakenType t)
    m :< TM.PrimType pt ->
      m :< WT.PrimType pt
    m :< TM.Void ->
      m :< WT.Void
    m :< TM.Resource dd resourceID -> do
      m :< WT.Resource dd resourceID

weakenMagic :: Hint -> M.Magic BLT.BaseLowType TM.Type TM.Term -> M.WeakMagic WT.WeakType WT.WeakType WT.WeakTerm
weakenMagic m magic = do
  case magic of
    M.LowMagic lowMagic ->
      M.WeakMagic $
        M.LowMagic $
          case lowMagic of
            LM.Cast from to value ->
              LM.Cast (weakenType from) (weakenType to) (weaken value)
            LM.Store t unit value pointer ->
              LM.Store (WT.fromBaseLowType m t) (weakenType unit) (weaken value) (weaken pointer)
            LM.Load t pointer ->
              LM.Load (WT.fromBaseLowType m t) (weaken pointer)
            LM.Shift pointer offset ->
              LM.Shift (weaken pointer) (weaken offset)
            LM.Alloca t size ->
              LM.Alloca (WT.fromBaseLowType m t) (weaken size)
            LM.External domList cod extFunName args varArgs -> do
              let domList' = map (WT.fromBaseLowType m) domList
              let cod' = fmap (WT.fromBaseLowType m) cod
              let varArgs' = map (bimap weaken (WT.fromBaseLowType m)) varArgs
              LM.External domList' cod' extFunName (fmap weaken args) varArgs'
            LM.Global name t ->
              LM.Global name (WT.fromBaseLowType m t)
            LM.OpaqueValue e ->
              LM.OpaqueValue (weaken e)
            LM.CallType func arg1 arg2 arg3 ->
              LM.CallType (weaken func) (weaken arg1) (weaken arg2) (weaken arg3)
    M.Calloc sizeType num size ->
      M.WeakMagic $ M.Calloc (weakenType sizeType) (weaken num) (weaken size)
    M.Malloc sizeType size ->
      M.WeakMagic $ M.Malloc (weakenType sizeType) (weaken size)
    M.MallocOpaque sizeType size ->
      M.WeakMagic $ M.MallocOpaque (weakenType sizeType) (weaken size)
    M.Realloc sizeType ptr size ->
      M.WeakMagic $ M.Realloc (weakenType sizeType) (weaken ptr) (weaken size)
    M.Free unitType ptr ->
      M.WeakMagic $ M.Free (weakenType unitType) (weaken ptr)
    M.InspectType mid typeValueExpr e ->
      M.WeakMagic $ M.InspectType mid (weakenType typeValueExpr) (weakenType e)
    M.EqType moduleID typeExpr1 typeExpr2 ->
      M.WeakMagic $ M.EqType moduleID (weakenType typeExpr1) (weakenType typeExpr2)
    M.ShowType typeExpr ->
      M.WeakMagic $ M.ShowType (weakenType typeExpr)
    M.TextCons rune text ->
      M.WeakMagic $ M.TextCons (weaken rune) (weaken text)
    M.TextUncons mid text ->
      M.WeakMagic $ M.TextUncons mid (weaken text)
    M.MakeSwitch mid key fallback clauses ->
      M.WeakMagic $ M.MakeSwitch mid (weaken key) (weaken fallback) (weaken clauses)
    M.FreeVariables mid code ->
      M.WeakMagic $ M.FreeVariables mid (weaken code)
    M.CompileError msg ->
      M.WeakMagic $ M.CompileError (weaken msg)
    M.GetOriginFileName ->
      M.WeakMagic M.GetOriginFileName
    M.GetOriginLine ->
      M.WeakMagic M.GetOriginLine
    M.GetOriginColumn ->
      M.WeakMagic M.GetOriginColumn

weakenTypeBinder :: BinderF TM.Type -> BinderF WT.WeakType
weakenTypeBinder (m, k, x, t) =
  (m, k, x, weakenType t)

weakenLet :: (BinderF TM.Type, TM.Term) -> (BinderF WT.WeakType, WT.WeakTerm)
weakenLet ((m, k, x, t), e) =
  ((m, k, x, weakenType t), weaken e)

weakenAttr :: AttrL.Attr TM.Type -> AttrL.Attr WT.WeakType
weakenAttr AttrL.Attr {lamKind, identity} =
  case lamKind of
    LK.Normal name isDestinationPassing codType ->
      AttrL.Attr {lamKind = LK.Normal name isDestinationPassing (weakenType codType), identity}
    LK.Fix kind isDestinationPassing xt ->
      AttrL.Attr {lamKind = LK.Fix kind isDestinationPassing (weakenTypeBinder xt), identity}

weakenPrimValue :: PV.PrimValue TM.Type -> WPV.WeakPrimValue WT.WeakType
weakenPrimValue prim =
  case prim of
    PV.Int t _ integer ->
      WPV.Int (weakenType t) integer
    PV.Float t _ float ->
      WPV.Float (weakenType t) (doubleToExactFloat float)
    PV.Op op ->
      WPV.Op op
    PV.NoeticString t text ->
      WPV.NoeticString (weakenType t) text
    PV.NoeticBinary t bytes ->
      WPV.NoeticBinary (weakenType t) bytes
    PV.Text text ->
      WPV.Text text
    PV.Blob bytes ->
      WPV.Blob bytes
    PV.Rune r ->
      WPV.Rune r

weakenDecisionTree :: DT.DecisionTree TM.Type TM.Term -> DT.DecisionTree WT.WeakType WT.WeakTerm
weakenDecisionTree tree =
  case tree of
    DT.Leaf xs letSeq e -> do
      let letSeq' = map (bimap weakenTypeBinder weaken) letSeq
      let e' = weaken e
      DT.Leaf xs letSeq' e'
    DT.Unreachable ->
      DT.Unreachable
    DT.Switch (cursorVar, cursor) caseList -> do
      let cursor' = weakenType cursor
      let caseList' = weakenCaseList caseList
      DT.Switch (cursorVar, cursor') caseList'

weakenCaseList :: DT.CaseList TM.Type TM.Term -> DT.CaseList WT.WeakType WT.WeakTerm
weakenCaseList (fallbackClause, clauseList) = do
  let fallbackClause' = weakenDecisionTree fallbackClause
  let clauseList' = map weakenCase clauseList
  (fallbackClause', clauseList')

weakenCase :: DT.Case TM.Type TM.Term -> DT.Case WT.WeakType WT.WeakTerm
weakenCase decisionCase = do
  case decisionCase of
    DT.LiteralCase mPat i cont -> do
      let cont' = weakenDecisionTree cont
      DT.LiteralCase mPat i cont'
    DT.ConsCase record@(DT.ConsCaseRecord {..}) -> do
      let dataArgs' = map (bimap weakenType weakenType) dataArgs
      let consImpBinders' = map weakenTypeBinder consImpBinders
      let consBinders' = map weakenTypeBinder consBinders
      let cont' = weakenDecisionTree cont
      DT.ConsCase $
        record
          { DT.dataArgs = dataArgs',
            DT.consImpBinders = consImpBinders',
            DT.consBinders = consBinders',
            DT.cont = cont'
          }

weakenStmtKindTerm :: StmtKindTerm TM.Type -> StmtKindTerm WT.WeakType
weakenStmtKindTerm stmtKind =
  case stmtKind of
    Define ->
      Define
    Inline ->
      Inline
    Constant ->
      Constant
    Template ->
      Template
    DefineMeta ->
      DefineMeta
    Main t ->
      Main (weakenType t)
    DataIntro dataName dataParams consImpParams expConsParams discriminant -> do
      let dataParams' = map weakenTypeBinder dataParams
      let consImpParams' = map weakenTypeBinder consImpParams
      let expConsParams' = map weakenTypeBinder expConsParams
      DataIntro dataName dataParams' consImpParams' expConsParams' discriminant

weakenStmtKindType :: StmtKindType TM.Type -> StmtKindType WT.WeakType
weakenStmtKindType stmtKind =
  case stmtKind of
    Alias ->
      Alias
    Data dataName dataParams consInfoList isNominal -> do
      let dataParams' = map weakenTypeBinder dataParams
      let weakenConsInfo consInfo =
            consInfo
              { DI.consImpParams = map weakenTypeBinder (DI.consImpParams consInfo),
                DI.consParams = map weakenTypeBinder (DI.consParams consInfo)
              }
      let consInfoList' = map (second weakenConsInfo) consInfoList
      Data dataName dataParams' consInfoList' isNominal

weakenForeign :: F.Foreign -> WT.WeakForeign
weakenForeign foreignItem@(F.Foreign m _ _) =
  fmap (WT.fromBaseLowType m) foreignItem
