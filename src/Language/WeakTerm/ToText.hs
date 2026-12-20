module Language.WeakTerm.ToText
  ( Kit (..),
    MessageNaming,
    makeMessageNaming,
    getNamedTypeVars,
    toTextIndented,
    toTextType,
    toTextTypeNamed,
  )
where

import Control.Comonad.Cofree
import Data.ByteString qualified as BS
import Data.Containers.ListUtils (nubOrd, nubOrdOn)
import Data.IntMap qualified as IntMap
import Data.IntSet qualified as IntSet
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Language.Common.Attr.Data qualified as AttrD
import Language.Common.Attr.DataIntro qualified as AttrDI
import Language.Common.Attr.Lam qualified as AttrL
import Language.Common.Attr.VarGlobal qualified as AttrVG
import Language.Common.AttrSpec qualified as AS
import Language.Common.Binder
import Language.Common.CallConvSpec qualified as CCS
import Language.Common.CallSite (IsSourceArg)
import Language.Common.CodeVariant qualified as CV
import Language.Common.DecisionTree qualified as DT
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.ExactFloat (showExactFloat)
import Language.Common.ExternalName qualified as EN
import Language.Common.ForeignCodType qualified as FCT
import Language.Common.HoleID qualified as HID
import Language.Common.Ident
import Language.Common.Ident.Reify qualified as Ident
import Language.Common.ImpArgs qualified as ImpArgs
import Language.Common.LamKind qualified as LK
import Language.Common.Literal qualified as L
import Language.Common.LocalDefKind qualified as LDK
import Language.Common.LowMagic qualified as LM
import Language.Common.Magic qualified as M
import Language.Common.PiKind qualified as PK
import Language.Common.PrimOp qualified as PO
import Language.Common.PrimType.ToText qualified as PT
import Language.Common.Rune qualified as RU
import Language.Common.VarKind qualified as VK
import Language.WeakTerm.WeakPrimValue qualified as WPV
import Language.WeakTerm.WeakTerm qualified as WT

data Handle = Handle
  { showDD :: DD.DefiniteDescription -> T.Text,
    messageNaming :: Maybe MessageNaming
  }

data MessageNaming = MessageNaming
  { holeNumbers :: IntMap.IntMap Int,
    namedTypeVars :: [(Ident, T.Text)],
    typeVarNames :: IntMap.IntMap T.Text
  }

makeHandle :: (DD.DefiniteDescription -> T.Text) -> Handle
makeHandle f =
  Handle {showDD = f, messageNaming = Nothing}

data Kit = Kit
  { level :: Int,
    distinctVars :: Bool
  }

toTextIndented :: Kit -> WT.WeakTerm -> T.Text
toTextIndented kit term =
  case term of
    _ :< WT.Var x ->
      indentText (level kit) (showVariable (distinctVars kit) x)
    _ :< WT.VarGlobal _ x ->
      indentText (level kit) (DD.localLocator x)
    _ :< WT.PiIntro attr impParams expParams defaultParams e ->
      renderPiIntro kit attr impParams expParams defaultParams e
    _ :< WT.PiElim spec e impArgs expArgs _ ->
      if isIndentedApplication e
        then renderIndentedApplication kit e impArgs spec expArgs
        else
          indentText
            (level kit)
            (toTextIndented (atLevel kit 0) e <> renderImpArgs impArgs <> renderArgs kit spec expArgs)
    _ :< WT.PiElimExact e ->
      indentText (level kit) ("exact " <> toTextIndented (atLevel kit 0) e)
    _ :< WT.DataIntro (AttrDI.Attr {..}) consName _ _ consArgs ->
      indentText (level kit) $
        if isConstLike
          then DD.localLocator consName
          else showApp (DD.localLocator consName) (map (toTextIndented (atLevel kit 0)) consArgs)
    _ :< WT.DataElim isNoetic xets tree ->
      renderDataElim kit isNoetic xets tree
    _ :< WT.BoxIntro letSeq t ->
      indentText (level kit) $
        "box "
          <> T.intercalate ", " (map (renderBoxLet . (\((_, _, x, _), e) -> (x, e))) letSeq)
          <> inBrace (toTextIndented (atLevel kit 0) t)
    _ :< WT.BoxIntroLift _ e ->
      indentText (level kit) ("lift " <> inBrace (toTextIndented (atLevel kit 0) e))
    _ :< WT.EmbedIntro e ->
      indentText (level kit) ("embed " <> inBrace (toTextIndented (atLevel kit 0) e))
    _ :< WT.BoxElim castSeq (_, k, x, t) e1 _ e2 ->
      indentText (level kit) $
        "letbox "
          <> showVarWithKind (distinctVars kit) k x
          <> ": "
          <> toTextType t
          <> renderCastSuffix castSeq
          <> " = "
          <> toTextIndented (atLevel kit 0) e1
          <> "; "
          <> toTextIndented (atLevel kit 0) e2
    _ :< WT.CodeIntro codeVariant attrs e ->
      indentText (level kit) (CV.toText codeVariant <> " " <> showAttrs (AS.reifyAttrs attrs) <> inBrace (toTextIndented (atLevel kit 0) e))
    _ :< WT.CodeElim e ->
      indentText (level kit) ("unquote " <> inBrace (toTextIndented (atLevel kit 0) e))
    _ :< WT.TauIntro ty ->
      indentText (level kit) ("pack-type" <> inParen (toTextType ty))
    _ :< WT.TauElim (_, _, x) e1 e2 ->
      indentText (level kit) $
        "unpack-type "
          <> showVariable (distinctVars kit) x
          <> " = "
          <> toTextIndented (atLevel kit 0) e1
          <> "; "
          <> toTextIndented (atLevel kit 0) e2
    _ :< WT.Let (_, k, x, t) e1 e2 ->
      renderTermLet kit k x t e1 e2
    _ :< WT.LetRec kind attr mxt impParams expParams defaultParams e cont ->
      indentText (level kit) (renderLetRecHeader (distinctVars kit) kind attr mxt impParams expParams defaultParams)
        <> " {\n"
        <> toTextIndented (atLevel kit (level kit + 1)) e
        <> "\n"
        <> indentText (level kit) "};\n"
        <> toTextIndented kit cont
    _ :< WT.LetType (_, x) t e ->
      indentText (level kit) $
        "let-type "
          <> showVariable (distinctVars kit) x
          <> " = "
          <> toTextType t
          <> "; "
          <> toTextIndented (atLevel kit 0) e
    _ :< WT.Invoke tropeNames body ->
      indentText (level kit) $
        "invoke "
          <> T.intercalate ", " (map DD.localLocator tropeNames)
          <> "; "
          <> toTextIndented (atLevel kit 0) body
    _ :< WT.Prim primValue ->
      indentText (level kit) (showPrimValue primValue)
    _ :< WT.Magic magic ->
      indentText (level kit) (showMagic magic)
    _ :< WT.Annotation _ _ e ->
      toTextIndented kit e

toTextUnindented :: WT.WeakTerm -> T.Text
toTextUnindented =
  toTextIndented (Kit 0 False)

renderBoxLet :: (Ident, WT.WeakTerm) -> T.Text
renderBoxLet (x, e) =
  inParen (Ident.toText x <> ", " <> toTextUnindented e)

renderCastSuffix :: [(BinderF WT.WeakType, WT.WeakTerm)] -> T.Text
renderCastSuffix castSeq =
  case map (\((_, _, x, _), _) -> x) castSeq of
    [] ->
      ""
    names ->
      " on " <> T.intercalate ", " (map Ident.toText names)

isIndentedApplication :: WT.WeakTerm -> Bool
isIndentedApplication term =
  case term of
    _ :< WT.PiIntro {} ->
      True
    _ :< WT.Let {} ->
      True
    _ :< WT.LetRec {} ->
      True
    _ :< WT.DataElim {} ->
      True
    _ ->
      False

renderIndentedApplication ::
  Kit ->
  WT.WeakTerm ->
  ImpArgs.ImpArgs WT.WeakType ->
  CCS.CallConvSpec WT.WeakType ->
  [WT.WeakTerm] ->
  T.Text
renderIndentedApplication kit function impArgs spec expArgs =
  toTextIndented kit function
    <> renderImpArgs impArgs
    <> renderArgs kit spec expArgs

renderArgs :: Kit -> CCS.CallConvSpec WT.WeakType -> [WT.WeakTerm] -> T.Text
renderArgs kit spec expArgs = do
  let (isDestinationCall, sourceArgs) = CCS.marks (length expArgs) spec
  let destinationMark = if isDestinationCall then "@" else ""
  destinationMark <> inParen (T.intercalate ", " (zipWith (renderArg kit) expArgs sourceArgs))

renderArg :: Kit -> WT.WeakTerm -> IsSourceArg -> T.Text
renderArg kit arg isSourceArg = do
  let sourceMark = if isSourceArg then "~" else ""
  sourceMark <> toTextIndented (atLevel kit 0) arg

renderImpArgs :: ImpArgs.ImpArgs WT.WeakType -> T.Text
renderImpArgs impArgs =
  case impArgs of
    ImpArgs.Unspecified ->
      ""
    ImpArgs.FullySpecified [] ->
      ""
    ImpArgs.FullySpecified types ->
      inAngleBracket (T.intercalate ", " (map toTextType types))

renderPiIntro ::
  Kit ->
  AttrL.AttrF AS.AttrSpec WT.WeakType ->
  [BinderF WT.WeakType] ->
  [BinderF WT.WeakType] ->
  [(BinderF WT.WeakType, WT.WeakTerm)] ->
  WT.WeakTerm ->
  T.Text
renderPiIntro kit attr impParams expParams defaultParams e =
  indentText (level kit) (renderPiIntroHeader (distinctVars kit) attr impParams expParams defaultParams)
    <> " {\n"
    <> toTextIndented (atLevel kit (level kit + 1)) e
    <> "\n"
    <> indentText (level kit) "}"

renderPiIntroHeader ::
  Bool ->
  AttrL.AttrF AS.AttrSpec WT.WeakType ->
  [BinderF WT.WeakType] ->
  [BinderF WT.WeakType] ->
  [(BinderF WT.WeakType, WT.WeakTerm)] ->
  T.Text
renderPiIntroHeader distinct attr impParams expParams defaultParams =
  case AttrL.lamKind attr of
    LK.Fix kind isDestinationPassing (_, k, x, codType) ->
      LDK.toText kind
        <> " "
        <> showAttrs (AS.reifyAttrs (AttrL.typeAttrs attr))
        <> showVarWithKind distinct k x
        <> showSourceImpParams distinct impParams
        <> inParen (showFnDomParamList distinct expParams)
        <> showDefaultParams defaultParams
        <> (if isDestinationPassing then " ->> " else " -> ")
        <> toTextType codType
    LK.Normal _ isDestinationPassing _ ->
      showAttrs (AS.reifyAttrs (AttrL.typeAttrs attr))
        <> showSourceImpParams distinct impParams
        <> inParen (showFnDomParamList distinct expParams)
        <> showDefaultParams defaultParams
        <> (if isDestinationPassing then " =>>" else " =>")

renderLetRecHeader ::
  Bool ->
  LDK.LocalDefKind ->
  AttrL.AttrF AS.AttrSpec WT.WeakType ->
  BinderF WT.WeakType ->
  [BinderF WT.WeakType] ->
  [BinderF WT.WeakType] ->
  [(BinderF WT.WeakType, WT.WeakTerm)] ->
  T.Text
renderLetRecHeader distinct kind attr (_, k, x, _) impParams expParams defaultParams =
  LDK.toText kind
    <> " "
    <> showAttrs (AS.reifyAttrs (AttrL.typeAttrs attr))
    <> showVarWithKind distinct k x
    <> showSourceImpParams distinct impParams
    <> inParen (showFnDomParamList distinct expParams)
    <> showDefaultParams defaultParams
    <> (if LK.getIsDestinationPassing (AttrL.lamKind attr) then " ->> " else " -> ")
    <> toTextType (LK.getCodType (AttrL.lamKind attr))

showAttrs :: [T.Text] -> T.Text
showAttrs attrs =
  T.concat $ map (<> " ") attrs

showSourceImpParams :: Bool -> [BinderF WT.WeakType] -> T.Text
showSourceImpParams distinct impParams =
  if null impParams
    then ""
    else inAngleBracket (T.intercalate ", " (map (showSourceImpParam distinct) impParams))

showSourceImpParam :: Bool -> BinderF WT.WeakType -> T.Text
showSourceImpParam distinct (_, k, x, t) =
  showVarWithKind distinct k x <> ": " <> toTextType t

renderDataElim ::
  Kit ->
  Bool ->
  [(Ident, WT.WeakTerm, WT.WeakType)] ->
  DT.DecisionTree WT.WeakType WT.WeakTerm ->
  T.Text
renderDataElim kit isNoetic xets tree = do
  let keyword = if isNoetic then "case " else "match "
  indentText (level kit) (keyword <> showMatchArgs (distinctVars kit) xets <> " {")
    <> "\n"
    <> renderDecisionTree (atLevel kit (level kit + 1)) tree
    <> "\n"
    <> indentText (level kit) "}"

renderDecisionTree :: Kit -> DT.DecisionTree WT.WeakType WT.WeakTerm -> T.Text
renderDecisionTree kit tree =
  case tree of
    DT.Leaf xs letSeq cont -> do
      let leafVars = T.intercalate ", " (map (showVariable (distinctVars kit)) xs)
      indentText (level kit) ("leaf " <> inBracket leafVars <> " {")
        <> renderLeafLetSeq (atLevel kit (level kit + 1)) letSeq
        <> "\n"
        <> toTextIndented (atLevel kit (level kit + 1)) cont
        <> "\n"
        <> indentText (level kit) "}"
    DT.Unreachable ->
      indentText (level kit) "⊥"
    DT.Switch (cursor, cursorType) (fallbackClause, clauseList) -> do
      let cursorBinder = showVariable (distinctVars kit) cursor <> ": " <> toTextType cursorType
      indentText (level kit) ("switch (" <> cursorBinder <> ") {")
        <> T.concat (map (renderDecisionCase kit) clauseList)
        <> case clauseList of
          [] -> "\n"
          _ -> "\n"
        <> indentText (level kit) "| default =>"
        <> "\n"
        <> renderDecisionTree (atLevel kit (level kit + 1)) fallbackClause
        <> "\n"
        <> indentText (level kit) "}"

renderLeafLetSeq :: Kit -> [(BinderF WT.WeakType, WT.WeakTerm)] -> T.Text
renderLeafLetSeq kit letSeq =
  T.concat (map (renderLeafLet kit) letSeq)

renderLeafLet :: Kit -> (BinderF WT.WeakType, WT.WeakTerm) -> T.Text
renderLeafLet kit ((_, k, x, t), e) = do
  let binding =
        showVarWithKind (distinctVars kit) k x
          <> ": "
          <> toTextType t
          <> " = "
          <> toTextIndented (atLevel kit 0) e
  "\n"
    <> indentText (level kit) binding

renderDecisionCase :: Kit -> DT.Case WT.WeakType WT.WeakTerm -> T.Text
renderDecisionCase kit decisionCase =
  "\n"
    <> indentText (level kit) ("| " <> renderDecisionCaseLabel (distinctVars kit) decisionCase <> " =>")
    <> "\n"
    <> renderDecisionCaseBody (atLevel kit (level kit + 1)) decisionCase

renderDecisionCaseBody :: Kit -> DT.Case WT.WeakType WT.WeakTerm -> T.Text
renderDecisionCaseBody kit decisionCase =
  case decisionCase of
    DT.LiteralCase _ _ cont ->
      renderDecisionTree kit cont
    DT.ConsCase (DT.ConsCaseRecord {..}) ->
      renderDecisionTree kit cont

renderDecisionCaseLabel :: Bool -> DT.Case WT.WeakType WT.WeakTerm -> T.Text
renderDecisionCaseLabel distinct decisionCase =
  case decisionCase of
    DT.LiteralCase _ i _ ->
      renderLiteral i
    DT.ConsCase (DT.ConsCaseRecord {..}) ->
      DD.localLocator consDD
        <> if isConstLike
          then ""
          else "(" <> T.intercalate ", " (map (renderConstructorBinder distinct) consBinders) <> ")"

renderLiteral :: L.Literal -> T.Text
renderLiteral literal =
  case literal of
    L.Int value ->
      T.pack (show value)
    L.Rune rune ->
      RU.toLiteralText rune

renderConstructorBinder :: Bool -> BinderF WT.WeakType -> T.Text
renderConstructorBinder distinct (_, _, x, _) =
  showVariable distinct x

renderTermLet :: Kit -> VK.VarKind -> Ident -> WT.WeakType -> WT.WeakTerm -> WT.WeakTerm -> T.Text
renderTermLet kit k x t e1 e2 =
  renderTermBinding
    kit
    ("let " <> showVarWithKind (distinctVars kit) k x <> ": " <> toTextType t <> " =")
    e1
    e2

renderTermBinding :: Kit -> T.Text -> WT.WeakTerm -> WT.WeakTerm -> T.Text
renderTermBinding kit header value cont =
  case value of
    _ :< WT.PiIntro {} ->
      renderMultilineTermBinding kit header value cont
    _ :< WT.DataElim {} ->
      renderMultilineTermBinding kit header value cont
    _ :< WT.Let {} ->
      renderBlockTermBinding kit header value cont
    _ :< WT.LetRec {} ->
      renderBlockTermBinding kit header value cont
    _ ->
      indentText (level kit) (header <> " " <> toTextIndented (atLevel kit 0) value)
        <> ";\n"
        <> toTextIndented kit cont

renderMultilineTermBinding :: Kit -> T.Text -> WT.WeakTerm -> WT.WeakTerm -> T.Text
renderMultilineTermBinding kit header value cont =
  indentText (level kit) header
    <> "\n"
    <> toTextIndented (atLevel kit (level kit + 1)) value
    <> ";\n"
    <> toTextIndented kit cont

renderBlockTermBinding :: Kit -> T.Text -> WT.WeakTerm -> WT.WeakTerm -> T.Text
renderBlockTermBinding kit header value cont =
  indentText (level kit) (header <> " {")
    <> "\n"
    <> toTextIndented (atLevel kit (level kit + 1)) value
    <> "\n"
    <> indentText (level kit) "};"
    <> "\n"
    <> toTextIndented kit cont

atLevel :: Kit -> Int -> Kit
atLevel kit level' =
  kit {level = level'}

indentText :: Int -> T.Text -> T.Text
indentText level text =
  T.intercalate "\n" (map (T.replicate (level * 2) " " <>) (T.lines text))

toTextType :: WT.WeakType -> T.Text
toTextType =
  toTextType' (makeHandle DD.localLocator)

makeMessageNaming :: [WT.WeakType] -> MessageNaming
makeMessageNaming tys = do
  let holeIDs = nubOrd $ concatMap collectPrintedHoles tys
  let typeVars = nubOrdOn Ident.toInt $ concatMap (collectPrintedTypeVars IntSet.empty) tys
  let namedTypeVars = nameTypeVars typeVars
  MessageNaming
    { holeNumbers = IntMap.fromList $ zip holeIDs [0 ..],
      namedTypeVars,
      typeVarNames = IntMap.fromList $ map (\(x, name) -> (Ident.toInt x, name)) namedTypeVars
    }

nameTypeVars :: [Ident] -> [(Ident, T.Text)]
nameTypeVars xs = do
  let groups = Map.fromListWith (flip (++)) $ map (\x -> (Ident.toText x, [x])) xs
  let numbered = IntMap.fromList $ concatMap numberCollidingGroup $ Map.toList groups
  map (\x -> (x, IntMap.findWithDefault (Ident.toText x) (Ident.toInt x) numbered)) xs

numberCollidingGroup :: (T.Text, [Ident]) -> [(Int, T.Text)]
numberCollidingGroup (name, xs) =
  case xs of
    [_] ->
      []
    _ ->
      zipWith (\x i -> (Ident.toInt x, name <> "#" <> T.pack (show i))) xs [(1 :: Int) ..]

getNamedTypeVars :: MessageNaming -> [(Ident, T.Text)]
getNamedTypeVars =
  namedTypeVars

toTextTypeNamed :: (DD.DefiniteDescription -> T.Text) -> MessageNaming -> WT.WeakType -> T.Text
toTextTypeNamed f naming =
  toTextType' (Handle {showDD = f, messageNaming = Just naming})

lookupHoleNumber :: Handle -> HID.HoleID -> Maybe Int
lookupHoleNumber h i = do
  naming <- messageNaming h
  IntMap.lookup (HID.reify i) (holeNumbers naming)

showTypeVar :: Handle -> Ident -> T.Text
showTypeVar h x =
  case messageNaming h >>= IntMap.lookup (Ident.toInt x) . typeVarNames of
    Just name ->
      name
    Nothing ->
      showVariable False x

collectPrintedTypeVars :: IntSet.IntSet -> WT.WeakType -> [Ident]
collectPrintedTypeVars bound ty =
  case ty of
    _ :< WT.Tau ->
      []
    _ :< WT.TyVar x ->
      if isAnonymous x || IntSet.member (Ident.toInt x) bound
        then []
        else [x]
    _ :< WT.TyVarGlobal {} ->
      []
    _ :< WT.TyApp t args ->
      collectPrintedTypeVars bound t ++ concatMap (collectPrintedTypeVars bound) args
    _ :< WT.Pi piKind _ impParams expParams defaultParams cod -> do
      let bound' = foldr (IntSet.insert . Ident.toInt . getBinderIdent) bound impParams
      let printedBinders = if isForAllShaped piKind then impParams ++ defaultParams else expParams ++ defaultParams
      concatMap (\(_, _, _, t) -> collectPrintedTypeVars bound' t) printedBinders ++ collectPrintedTypeVars bound' cod
    _ :< WT.Data (AttrD.Attr {..}) _ es ->
      if isConstLike
        then []
        else concatMap (collectPrintedTypeVars bound) es
    _ :< WT.Box t ->
      collectPrintedTypeVars bound t
    _ :< WT.BoxNoema t ->
      collectPrintedTypeVars bound t
    _ :< WT.Embed t ->
      collectPrintedTypeVars bound t
    _ :< WT.Code _ t ->
      collectPrintedTypeVars bound t
    _ :< WT.PrimType _ ->
      []
    _ :< WT.Void ->
      []
    _ :< WT.Resource {} ->
      []
    _ :< WT.TypeHole {} ->
      []

collectPrintedHoles :: WT.WeakType -> [Int]
collectPrintedHoles ty =
  case ty of
    _ :< WT.Tau ->
      []
    _ :< WT.TyVar _ ->
      []
    _ :< WT.TyVarGlobal {} ->
      []
    _ :< WT.TyApp t args ->
      collectPrintedHoles t ++ concatMap collectPrintedHoles args
    _ :< WT.Pi piKind _ impParams expParams defaultParams cod -> do
      let binderHoles = concatMap (\(_, _, _, t) -> collectPrintedHoles t)
      if isForAllShaped piKind
        then binderHoles (impParams ++ defaultParams) ++ collectPrintedHoles cod
        else binderHoles (expParams ++ defaultParams) ++ collectPrintedHoles cod
    _ :< WT.Data (AttrD.Attr {..}) _ es ->
      if isConstLike
        then []
        else concatMap collectPrintedHoles es
    _ :< WT.Box t ->
      collectPrintedHoles t
    _ :< WT.BoxNoema t ->
      collectPrintedHoles t
    _ :< WT.Embed t ->
      collectPrintedHoles t
    _ :< WT.Code _ t ->
      collectPrintedHoles t
    _ :< WT.PrimType _ ->
      []
    _ :< WT.Void ->
      []
    _ :< WT.Resource {} ->
      []
    _ :< WT.TypeHole i _ ->
      [HID.reify i]

showArrow :: PK.PiKind -> T.Text
showArrow piKind =
  case piKind of
    PK.DestinationPassing _ ->
      " ->> "
    _ ->
      " -> "

isForAllShaped :: PK.PiKind -> Bool
isForAllShaped piKind =
  case piKind of
    PK.Normal isConstLike ->
      isConstLike
    PK.DestinationPassing isConstLike ->
      isConstLike
    PK.DataIntro _ ->
      True

toTextType' :: Handle -> WT.WeakType -> T.Text
toTextType' h ty =
  case ty of
    _ :< WT.Tau ->
      "type"
    _ :< WT.TyVar x ->
      showTypeVar h x
    _ :< WT.TyVarGlobal _ x ->
      showDD h x
    _ :< WT.TyApp t args -> do
      case t of
        _ :< WT.TyVarGlobal attr _
          | AttrVG.isConstLike attr ->
              toTextType' h t
        _ ->
          showApp (toTextType' h t) (map (toTextType' h) args)
    _ :< WT.Pi piKind piAttrs impParams expParams defaultParams cod ->
      if isForAllShaped piKind
        then showImpParamsForAll' h impParams defaultParams <> toTextType' h cod
        else showAttrs (AS.reifyAttrs piAttrs) <> showImpParams impParams <> inParen (showDomParamList' h expParams) <> showDefaultBinders' h defaultParams <> showArrow piKind <> toTextType' h cod
    _ :< WT.Data (AttrD.Attr {..}) name es -> do
      if isConstLike
        then showDD h name
        else showApp (showDD h name) (map (toTextType' h) es)
    _ :< WT.Box t ->
      "^" <> toTextType' h t
    _ :< WT.BoxNoema t ->
      "&" <> toTextType' h t
    _ :< WT.Embed t ->
      "$" <> toTextType' h t
    _ :< WT.Code attrs t ->
      showAttrs (AS.reifyAttrs attrs) <> "'" <> toTextType' h t
    _ :< WT.PrimType pt ->
      PT.toText pt
    _ :< WT.Void ->
      "void"
    _ :< WT.Resource dd _ -> do
      showDD h dd
    _ :< WT.TypeHole i es ->
      case lookupHoleNumber h i of
        Just n ->
          "#" <> T.pack (show n)
        Nothing ->
          "?" <> T.pack (show (HID.reify i)) <> "(" <> T.intercalate "," (map (toTextType' h) es) <> ")"

showImpParams :: [BinderF WT.WeakType] -> T.Text
showImpParams impParams =
  if null impParams
    then ""
    else inAngleBracket $ showImpDomParamList impParams

showDefaultParams :: [(BinderF WT.WeakType, WT.WeakTerm)] -> T.Text
showDefaultParams =
  showDefaultParams' (makeHandle DD.localLocator)

showFnDomParamList :: Bool -> [BinderF WT.WeakType] -> T.Text
showFnDomParamList distinct params =
  T.intercalate ", " (map (showFnDomParam distinct) params)

showMagic :: M.WeakMagic WT.WeakType WT.WeakType WT.WeakTerm -> T.Text
showMagic =
  showMagic' (makeHandle DD.localLocator)

showDefaultParams' :: Handle -> [(BinderF WT.WeakType, WT.WeakTerm)] -> T.Text
showDefaultParams' h defaultParams =
  if null defaultParams
    then ""
    else inBracket $ showDefaultDomParamList' h defaultParams

showImpParamsForAll' :: Handle -> [BinderF WT.WeakType] -> [BinderF WT.WeakType] -> T.Text
showImpParamsForAll' h impParams defaultParams = do
  let impParamsWithDefaults = map (,Nothing) impParams ++ map (,Nothing) defaultParams
  if null impParamsWithDefaults
    then ""
    else "∀ " <> T.intercalate " " (map (showDataImpParamWithDefault' h) impParamsWithDefaults) <> ". "

showDefaultBinders' :: Handle -> [BinderF WT.WeakType] -> T.Text
showDefaultBinders' h defaultParams =
  if null defaultParams
    then ""
    else inBracket $ showDefaultDomBinderList' h defaultParams

showImpDomParamList :: [BinderF WT.WeakType] -> T.Text
showImpDomParamList mxts =
  T.intercalate ", " $ map showImpDomParam mxts

showDefaultDomParamList' :: Handle -> [(BinderF WT.WeakType, WT.WeakTerm)] -> T.Text
showDefaultDomParamList' h mxts =
  T.intercalate ", " $ map (showDefaultDomParam' h) mxts

showDefaultDomBinderList' :: Handle -> [BinderF WT.WeakType] -> T.Text
showDefaultDomBinderList' h mxts =
  T.intercalate ", " $ map (showDefaultDomBinder' h) mxts

showImpDomParam :: BinderF WT.WeakType -> T.Text
showImpDomParam (_, k, x, _) =
  showVarWithKind False k x

showDefaultDomParam' :: Handle -> (BinderF WT.WeakType, WT.WeakTerm) -> T.Text
showDefaultDomParam' h ((_, k, x, t), defaultValue) =
  showVarWithKind False k x <> ": " <> toTextType' h t <> " := " <> toTextUnindented defaultValue

showDefaultDomBinder' :: Handle -> BinderF WT.WeakType -> T.Text
showDefaultDomBinder' h (_, k, x, t) =
  showVarWithKind False k x <> ": " <> toTextType' h t

showDataImpParamWithDefault' :: Handle -> (BinderF WT.WeakType, Maybe WT.WeakTerm) -> T.Text
showDataImpParamWithDefault' h ((_, k, x, t), maybeDefault) = do
  let baseArg =
        case t of
          _ :< WT.Tau -> showVarWithKind False k x
          _ -> "(" <> showVarWithKind False k x <> ": " <> toTextType' h t <> ")"
  case maybeDefault of
    Nothing -> baseArg
    Just defaultValue -> "(" <> baseArg <> " := " <> toTextUnindented defaultValue <> ")"

inParen :: T.Text -> T.Text
inParen s =
  "(" <> s <> ")"

inBrace :: T.Text -> T.Text
inBrace s =
  "{ " <> s <> " }"

inBracket :: T.Text -> T.Text
inBracket s =
  "[" <> s <> "]"

inAngleBracket :: T.Text -> T.Text
inAngleBracket s =
  "<" <> s <> ">"

showDomParam' :: Handle -> Bool -> BinderF WT.WeakType -> T.Text
showDomParam' h anyNamed (_, k, x, t) =
  if anyNamed
    then showVarWithKind False k x <> ": " <> toTextType' h t
    else varKindPrefix k <> toTextType' h t

anyNamedDomParam :: [BinderF WT.WeakType] -> Bool
anyNamedDomParam =
  any (\(_, _, x, _) -> not (isAnonymous x))

showFnDomParam :: Bool -> BinderF WT.WeakType -> T.Text
showFnDomParam distinct (_, k, x, t) =
  showVarWithKind distinct k x <> ": " <> toTextType t

showVarWithKind :: Bool -> VK.VarKind -> Ident -> T.Text
showVarWithKind distinct k x =
  varKindPrefix k <> showVariable distinct x

varKindPrefix :: VK.VarKind -> T.Text
varKindPrefix k =
  showAttrs (VK.reifyAttrs (VK.typeAttrs k))
    <> (if VK.isSource k then "+" else "")
    <> (if VK.isMarkedCopy k then "!" else "")

showDomParamList' :: Handle -> [BinderF WT.WeakType] -> T.Text
showDomParamList' h mxts =
  T.intercalate ", " $ map (showDomParam' h (anyNamedDomParam mxts)) mxts

showApp :: T.Text -> [T.Text] -> T.Text
showApp e es =
  e <> inParen (T.intercalate ", " es)

showVariable :: Bool -> Ident -> T.Text
showVariable distinct x =
  if isAnonymous x
    then "_"
    else if distinct then Ident.toText' x else Ident.toText x

showPrimValue :: WPV.WeakPrimValue WT.WeakType -> T.Text
showPrimValue primValue =
  case primValue of
    WPV.Int _ v ->
      T.pack (show v)
    WPV.Float _ v ->
      T.pack (showExactFloat v)
    WPV.Op op ->
      case op of
        PO.PrimUnaryOp name _ _ ->
          T.pack (show name)
        PO.PrimBinaryOp name _ _ ->
          T.pack (show name)
        PO.PrimCmpOp name _ _ ->
          T.pack (show name)
        PO.PrimConvOp name _ _ ->
          T.pack (show name)
    WPV.String _ _ bytes ->
      T.pack $ show $ BS.unpack bytes
    WPV.NoeticString _ text ->
      T.pack $ show text
    WPV.NoeticBinary _ bytes ->
      T.pack $ show $ BS.unpack bytes
    WPV.Text text ->
      T.pack $ show text
    WPV.Blob bytes ->
      T.pack $ show $ BS.unpack bytes
    WPV.Rune r ->
      RU.toLiteralText r

showMatchArgs :: Bool -> [(Ident, WT.WeakTerm, WT.WeakType)] -> T.Text
showMatchArgs distinct xets = do
  inParen $ T.intercalate ", " (map (showMatchArg' distinct) xets)

showMatchArg' :: Bool -> (Ident, WT.WeakTerm, WT.WeakType) -> T.Text
showMatchArg' distinct (x, e, t) = do
  showVariable distinct x <> ": " <> toTextType t <> " = " <> toTextIndented (Kit 0 distinct) e

showMagic' :: Handle -> M.WeakMagic WT.WeakType WT.WeakType WT.WeakTerm -> T.Text
showMagic' h (M.WeakMagic magic) =
  case magic of
    M.LowMagic lowMagic ->
      showLowMagic' h lowMagic
    M.Calloc sizeType num size ->
      "magic calloc"
        <> inParen
          ( toTextType' h sizeType
              <> ", "
              <> toTextUnindented num
              <> ", "
              <> toTextUnindented size
          )
    M.Malloc sizeType size ->
      "magic malloc" <> inParen (toTextType' h sizeType <> ", " <> toTextUnindented size)
    M.MallocOpaque sizeType size ->
      "magic malloc-opaque" <> inParen (toTextType' h sizeType <> ", " <> toTextUnindented size)
    M.Realloc sizeType ptr size ->
      "magic realloc"
        <> inParen
          ( toTextType' h sizeType
              <> ", "
              <> toTextUnindented ptr
              <> ", "
              <> toTextUnindented size
          )
    M.Free _ ptr ->
      "magic free" <> inParen (toTextUnindented ptr)
    M.InspectType _ typeValueExpr e ->
      "magic inspect-type" <> inParen (toTextType' h typeValueExpr <> ", " <> toTextType' h e)
    M.EqType _ typeExpr1 typeExpr2 ->
      "magic eq-type" <> inParen (toTextType' h typeExpr1 <> ", " <> toTextType' h typeExpr2)
    M.ShowType typeExpr ->
      "magic show-type" <> inParen (toTextType' h typeExpr)
    M.TextCons rune text ->
      "magic text-cons" <> inParen (toTextUnindented rune <> ", " <> toTextUnindented text)
    M.TextUncons _ text ->
      "magic text-uncons" <> inParen (toTextUnindented text)
    M.MakeSwitch _ key fallback clauses ->
      "magic make-switch"
        <> inParen
          ( toTextUnindented key
              <> ", "
              <> toTextUnindented fallback
              <> ", "
              <> toTextUnindented clauses
          )
    M.FreeVariables _ code ->
      "magic free-variables" <> inParen (toTextUnindented code)
    M.CompileError msg ->
      "magic compile-error" <> inParen (toTextUnindented msg)
    M.GetOriginFileName ->
      "magic get-origin-file-name()"
    M.GetOriginLine ->
      "magic get-origin-line()"
    M.GetOriginColumn ->
      "magic get-origin-column()"

showLowMagic' :: Handle -> LM.LowMagic WT.WeakType WT.WeakType WT.WeakTerm -> T.Text
showLowMagic' h lowMagic =
  case lowMagic of
    LM.Cast from to value ->
      "magic cast" <> inParen (toTextType' h from <> ", " <> toTextType' h to <> ", " <> toTextUnindented value)
    LM.Store t unit value pointer ->
      "magic store"
        <> inParen
          ( toTextType' h t
              <> ", "
              <> toTextType' h unit
              <> ", "
              <> toTextUnindented value
              <> ", "
              <> toTextUnindented pointer
          )
    LM.Load t pointer ->
      "magic load" <> inParen (toTextType' h t <> ", " <> toTextUnindented pointer)
    LM.Shift pointer offset ->
      "magic shift" <> inParen (toTextUnindented pointer <> ", " <> toTextUnindented offset)
    LM.Alloca t size ->
      "magic alloca" <> inParen (toTextType' h t <> ", " <> toTextUnindented size)
    LM.External domList cod extFunName args varArgs -> do
      let domStr = T.intercalate ", " (map (toTextType' h) domList)
      let codStr = showForeignCodType' h cod
      let argsStr = T.intercalate ", " (map (toTextUnindented) args)
      let varArgsStr = T.intercalate ", " (map (\(a, t) -> toTextType' h t <> " " <> toTextUnindented a) varArgs)
      let allArgs = if null varArgs then argsStr else argsStr <> ", " <> varArgsStr
      "magic external "
        <> T.pack (show extFunName)
        <> inAngleBracket domStr
        <> ": "
        <> codStr
        <> inParen allArgs
    LM.Global name _ ->
      "magic external " <> EN.reify name
    LM.OpaqueValue e ->
      "magic opaque" <> inParen (toTextUnindented e)
    LM.CallType func arg1 arg2 arg3 ->
      "magic call-type"
        <> inParen
          ( toTextUnindented func
              <> ", "
              <> toTextUnindented arg1
              <> ", "
              <> toTextUnindented arg2
              <> ", "
              <> toTextUnindented arg3
          )

showForeignCodType' :: Handle -> FCT.ForeignCodType WT.WeakType -> T.Text
showForeignCodType' h cod =
  case cod of
    FCT.Cod t -> toTextType' h t
    FCT.Void -> "void"
