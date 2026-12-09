{- HLINT ignore "Use list comprehension" -}

module Language.RawTerm.RawTerm.ToDoc
  ( toDoc,
    docFromType,
    docFromName,
    docFromParams,
    docFromConsParams,
    docFromImpParams,
    docFromDef,
    docFromDefaultParam,
    docFromTypeDef,
    docFromGeist,
    docFromSimpleGeist,
    attachComment,
    attachLeadingComment,
    docFromNominalDefaultParam,
  )
where

import Control.Comonad.Cofree
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Language.Common.Attr.Data qualified as AttrD
import Language.Common.AttrSpec qualified as AS
import Language.Common.CallSite (IsDestinationCall, IsSourceArg)
import Language.Common.CodeVariant qualified as CV
import Language.Common.Const (isAnonymousName)
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.ExternalName qualified as EN
import Language.Common.Key
import Language.Common.LocalDefKind qualified as LDK
import Language.Common.Rune qualified as RU
import Language.Common.VarKind qualified as VK
import Language.RawTerm.LetKind qualified as LetKind
import Language.RawTerm.Locator qualified as Locator
import Language.RawTerm.Name qualified as N
import Language.RawTerm.NecessityVariant qualified as NV
import Language.RawTerm.RawBinder
import Language.RawTerm.RawIdent
import Language.RawTerm.RawPattern qualified as RP
import Language.RawTerm.RawTerm
import Language.RawTerm.RawTerm qualified as RT
import Logger.Hint
import PrettyPrinter.Doc qualified as D
import PrettyPrinter.Piece qualified as PI
import SyntaxTree.C
import SyntaxTree.C.ToDoc qualified as C
import SyntaxTree.Series qualified as SE
import SyntaxTree.Series.ToDoc qualified as SE

toDoc :: RawTerm -> D.Doc
toDoc term =
  case term of
    _ :< Var varOrLocator ->
      docFromName varOrLocator
    _ :< VarGlobal dd _ ->
      D.text $ DD.reify dd -- unreachable
    _ :< PiIntro c def -> do
      docFromLambda c def
    _ :< PiIntroFunction c def -> do
      docFromDef D.text docFromDefaultParam "function" c def
    _ :< PiElim e c1 mImpArgs isDestinationCall c2 expArgs c3 mDefaultArgs -> do
      PI.arrange
        [ PI.inject $ attachComment (c1 ++ c2 ++ c3) $ D.join [toDoc e, docFromDestinationMark isDestinationCall],
          PI.inject $ docFromImpArgs mImpArgs,
          PI.inject $ SE.toDoc $ fmap docFromMarkedArg expArgs,
          PI.inject $ maybe D.Nil docFromPiElimKeyArgs mDefaultArgs
        ]
    _ :< PiElimImplicit name c impArgs -> do
      PI.arrange
        [ PI.inject $ attachComment c $ docFromName name,
          PI.inject $ docFromImpArgs $ Just impArgs
        ]
    _ :< PiElimByKey name c mImpArgs isDestinationCall c2 kvs restArg -> do
      PI.arrange
        [ PI.inject $ attachComment (c ++ c2) $ D.join [docFromName name, docFromDestinationMark isDestinationCall],
          PI.inject $ docFromImpArgs mImpArgs,
          PI.inject $ docFromPiElimKeyArgsWithRest kvs restArg
        ]
    _ :< PiElimRule name c es -> do
      PI.arrange
        [ PI.inject $ attachComment c $ docFromMetaName name,
          PI.inject $ SE.toDoc $ fmap toDoc es
        ]
    _ :< PiElimMeta name c mImpArgs c2 es c3 mDefaultArgs -> do
      PI.arrange
        [ PI.inject $ attachComment (c ++ c2 ++ c3) $ docFromMetaName name,
          PI.inject $ docFromImpArgs mImpArgs,
          PI.inject $ SE.toDoc $ fmap toDoc es,
          PI.inject $ maybe D.Nil docFromPiElimKeyArgs mDefaultArgs
        ]
    _ :< PiElimMetaByKey name c mImpArgs c2 kvs -> do
      PI.arrange
        [ PI.inject $ attachComment (c ++ c2) $ docFromMetaName name,
          PI.inject $ docFromImpArgs mImpArgs,
          PI.inject $ docFromPiElimKeyArgs kvs
        ]
    _ :< PiElimExact c e ->
      PI.arrange
        [ PI.delimiterLeftAligned $ D.text "exact",
          PI.inject $ attachComment c $ toDoc e
        ]
    _ :< DataIntro _ dataIntroName _ _ _ ->
      D.text $ DD.reify dataIntroName
    _ :< DataElim c isNoetic es patternRowList -> do
      D.join
        [ PI.arrange
            [ PI.beforeBareSeries $ if isNoetic then D.text "case" else D.text "match",
              PI.bareSeries $ attachComment c $ SE.toDoc $ fmap toDoc es
            ],
          SE.toClausesDoc $ fmap clauseDocFromPatternRow patternRowList
        ]
    m :< BoxIntro c1 c2 vs (e, c3) -> do
      PI.arrange $
        [PI.horizontal $ attachComment c1 $ D.text "box"]
          ++ piecesFromQuoteVarList vs
          ++ [PI.inject $ toDoc $ m :< Brace c2 (e, c3)]
    m :< BoxIntroLift c1 c2 (e, c3) -> do
      PI.arrange
        [ PI.horizontal $ attachComment c1 $ D.text "lift",
          PI.inject $ toDoc $ m :< Brace c2 (e, c3)
        ]
    m :< EmbedIntro c1 c2 (e, c3) -> do
      PI.arrange
        [ PI.horizontal $ attachComment c1 $ D.text "embed",
          PI.inject $ toDoc $ m :< Brace c2 (e, c3)
        ]
    _ :< BoxElim nv _ c1 mxt c2 noeticVarList c3 e c4 _ c5 cont _ -> do
      let keyword = NV.toText nv
      D.join
        [ PI.arrange $
            [ PI.beforeBareSeries $ D.text keyword,
              PI.bareSeries $ D.join [attachComment c1 $ docFromLetBinder mxt, C.toDoc c2]
            ]
              ++ piecesFromNoeticVarList noeticVarList,
          docFromLetBody c3 e,
          D.line,
          attachLeadingComment (c4 ++ c5) $ toDoc cont
        ]
    m :< CodeIntro codeVariant attrs c1 c2 (e, c3) -> do
      PI.arrange
        [ PI.horizontal $ attachComment c1 $ D.text $ T.unwords $ CV.toText codeVariant : AS.reifyAttrs attrs,
          PI.inject $ toDoc $ m :< Brace c2 (e, c3)
        ]
    m :< CodeElim c1 c2 (e, c3) -> do
      PI.arrange
        [ PI.horizontal $ attachComment c1 $ D.text "unquote",
          PI.inject $ toDoc $ m :< Brace c2 (e, c3)
        ]
    _ :< TauIntro c1 (c2, (ty, c3)) -> do
      PI.arrange
        [ PI.horizontal $ attachComment c1 $ D.text "pack-type",
          PI.inject $ docFromBlock (c2, (docFromType ty, c3))
        ]
    _ :< TauElim c1 (_, k, x, c2) c3 e1 c4 _ c5 e2 _ -> do
      D.join
        [ PI.arrange
            [ PI.beforeBareSeries $ D.text "unpack-type",
              PI.bareSeries $ attachComment (c1 ++ c2) $ prefixUnsafeTypeAttrs k $ docFromName $ N.Bare x
            ],
          docFromLetBody c3 e1,
          D.line,
          attachLeadingComment (c4 ++ c5) $ toDoc e2
        ]
    _ :< Embody e ->
      D.join [D.text "*", toDoc e]
    _ :< Let letKind c1 mxt c2 c3 e c4 _ c5 cont _ -> do
      D.join
        [ PI.arrange
            [ PI.beforeBareSeries $ D.text $ LetKind.toText letKind,
              PI.bareSeries $ D.join [attachComment c1 $ docFromLetBinder mxt, C.toDoc c2]
            ],
          docFromLetBody c3 e,
          D.line,
          attachLeadingComment (c4 ++ c5) $ toDoc cont
        ]
    _ :< LetOn letKind c1 mxt c2 noeticVarList c3 e c4 _ c5 cont _ -> do
      D.join
        [ PI.arrange $
            [ PI.beforeBareSeries $ D.text $ LetKind.toText letKind,
              PI.bareSeries $ D.join [attachComment c1 $ docFromLetBinder mxt, C.toDoc c2]
            ]
              ++ piecesFromNoeticVarList noeticVarList,
          docFromLetBody c3 e,
          D.line,
          attachLeadingComment (c4 ++ c5) $ toDoc cont
        ]
    _ :< LetRec kind c1 def c2 _ c3 cont _ -> do
      D.join
        [ docFromDef (docFromName . N.Bare) docFromDefaultParam (LDK.toText kind) c1 def,
          D.text ";",
          C.toDoc c2,
          D.line,
          attachLeadingComment c3 $ toDoc cont
        ]
    _ :< Pin c1 mxt c2 noeticVarList c3 e1 c4 _ c5 e2 _ -> do
      D.join
        [ PI.arrange $
            [ PI.beforeBareSeries $ D.text "pin",
              PI.bareSeries $ D.join [attachComment c1 $ docFromPiIntroParam mxt, C.toDoc c2]
            ]
              ++ piecesFromNoeticVarList noeticVarList,
          docFromLetBody c3 e1,
          D.line,
          attachLeadingComment (c4 ++ c5) $ toDoc e2
        ]
    _ :< Invoke c1 tropeNames c2 body -> do
      D.join
        [ PI.arrange
            [ PI.beforeBareSeries $ attachComment c1 $ D.text "invoke",
              PI.bareSeriesWithoutSpace $ SE.toDoc $ fmap (docFromName . snd) tropeNames,
              PI.inject $ D.text ";",
              PI.inject $ C.toDoc c2
            ],
          D.line,
          toDoc body
        ]
    _ :< String txt -> do
      D.text $ "\"" <> txt <> "\""
    _ :< RuneIntro r -> do
      D.text $ "`" <> T.replace "`" "\\`" (RU.asText r) <> "`"
    _ :< Magic c magic -> do
      case magic of
        Cast c1 from to e mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic cast",
              docFromMagicArgs
                mc
                [ RT.mapEL docFromType from,
                  RT.mapEL docFromType to,
                  RT.mapEL toDoc e
                ]
            ]
        Store c1 t value pointer mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic store",
              docFromMagicArgs
                mc
                [ RT.mapEL docFromType t,
                  RT.mapEL toDoc value,
                  RT.mapEL toDoc pointer
                ]
            ]
        Load c1 t pointer mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic load",
              docFromMagicArgs
                mc
                [ RT.mapEL docFromType t,
                  RT.mapEL toDoc pointer
                ]
            ]
        Shift c1 pointer offset mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic shift",
              docFromMagicArgs mc [RT.mapEL toDoc pointer, RT.mapEL toDoc offset]
            ]
        Alloca c1 t size mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic alloca",
              docFromMagicArgs
                mc
                [ RT.mapEL docFromType t,
                  RT.mapEL toDoc size
                ]
            ]
        Calloc c1 num size mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic calloc",
              docFromMagicArgs mc [RT.mapEL toDoc num, RT.mapEL toDoc size]
            ]
        Malloc c1 size mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic malloc",
              docFromMagicArgs mc [RT.mapEL toDoc size]
            ]
        MallocOpaque c1 size mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic malloc-opaque",
              docFromMagicArgs mc [RT.mapEL toDoc size]
            ]
        Realloc c1 ptr size mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic realloc",
              docFromMagicArgs mc [RT.mapEL toDoc ptr, RT.mapEL toDoc size]
            ]
        Free c1 ptr mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic free",
              docFromMagicArgs mc [RT.mapEL toDoc ptr]
            ]
        External c1 _ funcName c2 args varArgsOrNone -> do
          let args' = SE.toDoc $ fmap toDoc args
          case varArgsOrNone of
            Nothing ->
              D.join
                [ attachComment (c ++ c1) $ D.text $ "magic external " <> EN.reify funcName,
                  attachComment c2 args'
                ]
            Just (c3, varArgs) -> do
              PI.arrange
                [ PI.inject $ attachComment (c ++ c1) $ D.text $ "magic external " <> EN.reify funcName,
                  PI.inject $ attachComment c2 args',
                  PI.inject $ attachComment c3 $ SE.toDoc $ fmap docFromVarArg varArgs
                ]
        Global c1 _ name -> do
          attachComment (c ++ c1) $ D.text $ "magic external " <> EN.reify name
        OpaqueValue c1 (c2, (e, c3)) -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic opaque-value ",
              docFromBlock' True (c2, (toDoc e, c3))
            ]
        CallType c1 func arg1 arg2 arg3 mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic call-type",
              docFromMagicArgs
                mc
                [ RT.mapEL toDoc func,
                  RT.mapEL toDoc arg1,
                  RT.mapEL toDoc arg2,
                  RT.mapEL toDoc arg3
                ]
            ]
        InspectType c0 (c1, (e, c2)) mc -> do
          D.join
            [ attachComment (c ++ c0) $ D.text "magic inspect-type",
              docFromMagicArgs mc [(c1, (docFromType e, c2))]
            ]
        EqType c0 (c1, (t1, c2)) (c3, (t2, c4)) mc -> do
          D.join
            [ attachComment (c ++ c0) $ D.text "magic eq-type",
              docFromMagicArgs
                mc
                [ (c1, (docFromType t1, c2)),
                  (c3, (docFromType t2, c4))
                ]
            ]
        ShowType c1 (c2, (typeExpr, c3)) mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic show-type",
              docFromMagicArgs mc [(c2, (docFromType typeExpr, c3))]
            ]
        TextCons c1 (c2, (rune, c3)) (c4, (text, c5)) mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic text-cons",
              docFromMagicArgs
                mc
                [ (c2, (toDoc rune, c3)),
                  (c4, (toDoc text, c5))
                ]
            ]
        TextUncons c1 (c2, (text, c3)) mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic text-uncons",
              docFromMagicArgs mc [(c2, (toDoc text, c3))]
            ]
        MakeSwitch c1 key fallback clauses mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic make-switch",
              docFromMagicArgs
                mc
                [ RT.mapEL toDoc key,
                  RT.mapEL toDoc fallback,
                  RT.mapEL toDoc clauses
                ]
            ]
        FreeVariables c1 (c2, (code, c3)) mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic free-variables",
              docFromMagicArgs mc [(c2, (toDoc code, c3))]
            ]
        CompileError c1 (c2, (msg, c3)) mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic compile-error",
              docFromMagicArgs mc [(c2, (toDoc msg, c3))]
            ]
        GetOriginFileName c1 c2 -> do
          D.join
            [ attachComment (c ++ c1 ++ c2) $ D.text "magic get-origin-file-name",
              SE.toDoc $ SE.fromListWithComment (Just SE.Paren) SE.Comma ([] :: [(C, (D.Doc, C))])
            ]
        GetOriginLine c1 c2 -> do
          D.join
            [ attachComment (c ++ c1 ++ c2) $ D.text "magic get-origin-line",
              SE.toDoc $ SE.fromListWithComment (Just SE.Paren) SE.Comma ([] :: [(C, (D.Doc, C))])
            ]
        GetOriginColumn c1 c2 -> do
          D.join
            [ attachComment (c ++ c1 ++ c2) $ D.text "magic get-origin-column",
              SE.toDoc $ SE.fromListWithComment (Just SE.Paren) SE.Comma ([] :: [(C, (D.Doc, C))])
            ]
    _ :< Annotation {} -> do
      D.text "<annot>"
    _ :< If ifClause elseIfClauseList elseBody -> do
      let clauses = map (mapKeywordClause toDoc) (ifClause : elseIfClauseList)
      let elseBody' = RT.mapEL toDoc elseBody
      let isVertical = any isVerticalKeywordClause clauses || isVerticalBlock elseBody'
      let clauses' = zipWith (docFromKeywordClause isVertical) ("if" : repeat "else-if") clauses
      PI.arrange
        [ PI.horizontal $ D.intercalate (D.text " ") clauses',
          PI.horizontal $ D.text "else",
          PI.inject $ docFromBlock' isVertical elseBody'
        ]
    _ :< When whenClause -> do
      docFromKeywordClause False "when" $ mapKeywordClause toDoc whenClause
    _ :< With withClause -> do
      docFromKeywordClause False "with" $ mapKeywordClause toDoc withClause
    _ :< Seq (e1, c1) c2 e2 -> do
      D.join [toDoc e1, D.text ";", D.line, attachLeadingComment (c1 ++ c2) $ toDoc e2]
    _ :< SeqEnd e1 -> do
      D.join [toDoc e1, D.text ";"]
    _ :< Admit ->
      D.text "admit"
    _ :< Introspect c1 key c2 clauseList -> do
      PI.arrange
        [ PI.horizontal $ attachComment (c1 ++ c2) $ D.text "introspect",
          PI.horizontal $ D.text key,
          PI.inject $ SE.toClausesDoc $ fmap clauseDocFromIntrospectClause clauseList
        ]
    _ :< Static c1 _ staticItem -> do
      PI.arrange
        [ PI.horizontal $ attachComment c1 $ D.text "static",
          PI.inject $
            case staticItem of
              RT.StaticFileKey path ->
                D.text path
        ]
    _ :< Brace c1 (e, c2) -> do
      docFromBlock (c1, (toDoc e, c2))
    _ :< Int i ->
      D.text $ T.pack (show i)

docFromType :: RawType -> D.Doc
docFromType ty =
  case ty of
    _ :< Tau ->
      D.text "type"
    _ :< TypeHole {} ->
      D.text "_"
    _ :< TyVar name ->
      docFromName name
    _ :< TyApp t c args ->
      PI.arrange
        [ PI.inject $ docFromType t,
          PI.inject $ attachComment c $ SE.toDoc $ fmap docFromType args
        ]
    _ :< Pi (typeAttrs, cAttrs) (impParams, c1) (expParams, c3) (defaultParams, c2) piKind c cod _ -> do
      let hasDefault = not (SE.isEmpty defaultParams)
      let expParamsBase = SE.toDoc $ fmap (docFromPiParam (anyNamedBinder $ SE.extract expParams)) expParams
      let defaultParamsBase = docFromDefaultParamBinders defaultParams
      let expParamsWithImp = attachComment c1 expParamsBase
      let defaultParamsWithExpComment =
            if hasDefault
              then attachComment c3 defaultParamsBase
              else defaultParamsBase
      let cArrow =
            (if hasDefault then [] else c3) ++ c2
      attachComment cAttrs $
        PI.arrange
          [ PI.horizontal $ docFromAttrWords $ VK.reifyAttrs typeAttrs,
            PI.container $ docFromImpParams impParams,
            PI.container expParamsWithImp,
            PI.container defaultParamsWithExpComment,
            PI.delimiter $ attachComment cArrow $ D.text (codArrow (isDestinationPassingPiKind piKind)),
            PI.inject $ attachComment c $ docFromType cod
          ]
    _ :< Data (AttrD.Attr {isConstLike}) dataName es -> do
      let base = D.text $ DD.reify dataName
      if isConstLike
        then base
        else
          PI.arrange
            [ PI.inject base,
              PI.inject $ SE.toDoc $ docFromType <$> SE.fromList' es
            ]
    _ :< Box t -> do
      D.join [D.text "^", docFromType t]
    _ :< BoxNoema t ->
      D.join [D.text "&", docFromType t]
    _ :< Embed t ->
      D.join [D.text "$", docFromType t]
    _ :< Code attrs t -> do
      prefixAttrs (VK.reifyAttrs attrs) $ D.join [D.text "'", docFromType t]
    _ :< Rune ->
      D.text "rune"
    _ :< Pointer ->
      D.text "pointer"
    _ :< Void ->
      D.text "void"
    _ :< Option t ->
      D.join [D.text "?", docFromType t]
    _ :< TyBrace c1 (t, c2) -> do
      docFromBlock (c1, (docFromType t, c2))
    _ :< TyIntrospect c1 key c2 clauseList -> do
      PI.arrange
        [ PI.horizontal $ attachComment (c1 ++ c2) $ D.text "introspect",
          PI.horizontal $ D.text key,
          PI.inject $ SE.toClausesDoc $ fmap clauseDocFromTypeIntrospectClause clauseList
        ]

docFromDef :: (a -> D.Doc) -> ((RawBinder RawType, v) -> D.Doc) -> T.Text -> C -> RT.RawDefF v a -> D.Doc
docFromDef docFromGeistName docFromGeistDefaultParam keyword c def = do
  attachComment c $
    D.join
      [ D.text keyword,
        D.text " ",
        docFromGeist docFromGeistName docFromGeistDefaultParam $ RT.geist def,
        D.text " ",
        docFromBlock (RT.leadingComment def, (toDoc $ RT.body def, RT.trailingComment def))
      ]

docFromLambda :: C -> RT.FuncInfo -> D.Doc
docFromLambda c def = do
  let geist = RT.geist def
  attachComment c $
    PI.arrange
      [ PI.horizontal $ docFromAttrWords $ AS.reifyAttrs $ RT.typeAttrs geist,
        PI.horizontal $ docFromSimpleGeist (const D.Nil) docFromDefaultParam geist,
        PI.horizontal $ D.text (lambdaArrow (RT.isDestinationPassing geist)),
        PI.inject $ docFromBlock (RT.leadingComment def, (toDoc $ RT.body def, RT.trailingComment def))
      ]

docFromTypeDef :: (a -> D.Doc) -> T.Text -> C -> RT.RawTypeDef a -> D.Doc
docFromTypeDef docFromGeistName keyword c def = do
  attachComment c $
    D.join
      [ D.text keyword,
        D.text " ",
        docFromSimpleGeist docFromGeistName docFromDefaultParam $ RT.typeGeist def,
        D.text " ",
        docFromBlock (RT.typeLeadingComment def, (docFromType $ RT.typeBody def, RT.typeTrailingComment def))
      ]

docFromKeywordClause :: Bool -> T.Text -> KeywordClause D.Doc -> D.Doc
docFromKeywordClause forceVertical k (cond, body) = do
  D.join
    [ PI.arrange
        [ PI.beforeBareSeries $ D.text k,
          PI.bareSeries $ docFromCondition cond
        ],
      docFromBlock' forceVertical body
    ]

docFromCondition :: EL D.Doc -> D.Doc
docFromCondition (c1, (cond, c2)) =
  D.join [attachComment c1 cond, C.toHoistedDoc c2]

isVerticalKeywordClause :: KeywordClause D.Doc -> Bool
isVerticalKeywordClause (cond, body) =
  D.isMulti [docFromCondition cond] || isVerticalBlock body

docFromLetBody :: C -> RawTerm -> D.Doc
docFromLetBody c1 e = do
  case e of
    _ :< Brace c2 (e', c3) -> do
      let block = docFromBlock (c2, (toDoc e', c3))
      D.join [D.text "= ", attachComment c1 block, D.text ";"]
    _ ->
      PI.arrange
        [ PI.beforeBareSeries $ D.text "=",
          PI.letBody $ D.join [attachBodyComment c1 $ toDoc e, D.text ";"]
        ]

docFromBlock :: EL D.Doc -> D.Doc
docFromBlock =
  docFromBlock' False

isVerticalBlock :: EL D.Doc -> Bool
isVerticalBlock (c1, (body, c2)) =
  not (null c1 && null c2) || D.isMulti [body]

docFromBlock' :: Bool -> EL D.Doc -> D.Doc
docFromBlock' forceVertical block@(c1, (body, c2)) = do
  if forceVertical || isVerticalBlock block
    then
      D.join
        [ D.text "{",
          D.nest D.indent $ D.join [D.line, attachLeadingComment c1 body, C.toDoc c2],
          D.line,
          D.text "}"
        ]
    else D.join [D.text "{", body, D.text "}"]

docFromConsParams :: Maybe (SE.Series (RawBinder RawType)) -> D.Doc
docFromConsParams mParams =
  case mParams of
    Nothing ->
      D.Nil
    Just params ->
      SE.toDoc $ fmap (docFromPiParam (anyNamedBinder $ SE.extract params)) params

docFromParams :: Params RawType -> D.Doc
docFromParams (series, c) =
  attachComment c $ docFromBinders series

anyNamedBinder :: [RawBinder RawType] -> Bool
anyNamedBinder =
  any (\(_, _, x, _, _, _) -> not (isAnonymousName x))

docFromBinders :: SE.Series (RawBinder RawType) -> D.Doc
docFromBinders series =
  SE.toDoc $ fmap docFromPiIntroParam series

docFromNoeticVar :: (Hint, VK.VarKind, RawIdent) -> D.Doc
docFromNoeticVar (_, k, v) =
  prefixVarKind k $ docFromName $ N.Bare v

piecesFromNoeticVarList :: SE.Series (Hint, VK.VarKind, RawIdent) -> [PI.Piece]
piecesFromNoeticVarList vs =
  if SE.isEmpty vs
    then []
    else
      [ PI.beforeBareSeries $ D.text "on",
        PI.bareSeries $ SE.toDoc $ fmap docFromNoeticVar vs
      ]

piecesFromQuoteVarList :: SE.Series (Hint, VK.VarKind, RawIdent) -> [PI.Piece]
piecesFromQuoteVarList vs =
  if SE.isEmpty vs
    then []
    else [PI.horizontal $ SE.toDoc $ fmap docFromNoeticVar vs]

docFromPiParam :: Bool -> RawBinder RawType -> D.Doc
docFromPiParam anyNamed (m, k, x, c1, c2, t) = do
  let t' = docFromType t
  if isAnonymousName x && not anyNamed && not (VK.isMarkedCopy k)
    then attachComment (c1 ++ c2) $ prefixVarKind k t'
    else do
      let nameDoc = if isAnonymousName x then D.text "_" else D.text x
      docFromParam' (m, prefixVarKind k nameDoc, c1, c2, t')

docFromPiIntroParam :: RawBinder RawType -> D.Doc
docFromPiIntroParam (m, k, x, c1, c2, t) = do
  let x' = prefixVarKind k $ docFromName $ N.Bare x
  docFromParam (m, x', c1, c2, t)

docFromDefParam :: RawBinder RawType -> D.Doc
docFromDefParam (m, k, x, c1, c2, t) = do
  let x' = prefixVarKind k $ docFromName $ N.Bare x
  docFromParam' (m, x', c1, c2, docFromType t)

docFromDefaultParam :: (RawBinder RawType, RawTerm) -> D.Doc
docFromDefaultParam ((m, k, x, c1, c2, t), defaultValue) = do
  let x' = prefixVarKind k $ docFromName $ N.Bare x
  let baseParam = docFromParam (m, x', c1, c2, t)
  D.join [baseParam, D.text " := ", toDoc defaultValue]

docFromVarArg :: VarArg -> D.Doc
docFromVarArg (_, t, c1, e) = do
  D.join [attachComment c1 $ docFromType t, D.text " ", toDoc e]

docFromParam :: (a, D.Doc, C, C, RawType) -> D.Doc
docFromParam (m, x, c1, c2, t) = do
  case t of
    _ :< TypeHole {} ->
      attachComment (c1 ++ c2) x
    _ -> do
      docFromParam' (m, x, c1, c2, docFromType t)

docFromParam' :: (a, D.Doc, C, C, D.Doc) -> D.Doc
docFromParam' (_, x, c1, c2, t) = do
  PI.arrange
    [ PI.parameter $ attachComment c1 x,
      PI.inject $ typeAnnotOf $ attachComment c2 t
    ]

prefixUnsafeTypeAttrs :: VK.VarKind -> D.Doc -> D.Doc
prefixUnsafeTypeAttrs k doc =
  prefixAttrs (map VK.reifyUnsafeAttr (VK.attrList k)) doc

prefixVarKind :: VK.VarKind -> D.Doc -> D.Doc
prefixVarKind k doc = do
  let named = if VK.isMarkedCopy k then D.join [D.text "!", doc] else doc
  let marked = if VK.isSource k then D.join [D.text "+", named] else named
  prefixAttrs (VK.reifyAttrs (VK.typeAttrs k)) marked

prefixAttrs :: [T.Text] -> D.Doc -> D.Doc
prefixAttrs attrs doc =
  D.join $ map (\attr -> D.text (attr <> " ")) attrs ++ [doc]

docFromAttrWords :: [T.Text] -> D.Doc
docFromAttrWords attrs =
  case attrs of
    [] ->
      D.Nil
    _ ->
      D.text $ T.unwords attrs

isDestinationPassingPiKind :: RT.RawPiKind -> Bool
isDestinationPassingPiKind piKind =
  case piKind of
    RT.PiNormal ->
      False
    RT.PiDestinationPassing ->
      True
    RT.PiDataIntro ->
      False

docFromGeist :: (a -> D.Doc) -> ((RawBinder RawType, v) -> D.Doc) -> RT.RawGeistF v a -> D.Doc
docFromGeist
  docFromGeistName
  docFromGeistDefaultParam
  geist@( RT.RawGeist
            { name = (name, _),
              impParams = (impParams, _),
              defaultParams = (defaultParams, _),
              expParams = (expParams, _),
              cod = (_, cod),
              isConstLike,
              isDestinationPassing,
              typeAttrs
            }
          ) = do
    let codDelim =
          if isConstLike
            then PI.horizontal $ D.text ":"
            else PI.delimiterArrow $ D.text (codArrow isDestinationPassing)
    attachComment (geistComments geist) $
      PI.arrange
        [ PI.horizontal $ docFromAttrWords $ AS.reifyAttrs typeAttrs,
          PI.inject $ docFromGeistName name,
          PI.inject $ docFromImpParams impParams,
          PI.inject $ docFromDefParams isConstLike expParams,
          PI.inject $ docFromDefaultParams docFromGeistDefaultParam defaultParams,
          codDelim,
          PI.inject $ docFromType cod
        ]

docFromSimpleGeist :: (a -> D.Doc) -> ((RawBinder RawType, v) -> D.Doc) -> RT.RawGeistF v a -> D.Doc
docFromSimpleGeist
  docFromGeistName
  docFromGeistDefaultParam
  geist@( RT.RawGeist
            { name = (name, _),
              impParams = (impParams, _),
              defaultParams = (defaultParams, _),
              expParams = (expParams, _),
              isConstLike
            }
          ) =
    attachComment (geistComments geist) $
      PI.arrange
        [ PI.inject $ docFromGeistName name,
          PI.inject $ docFromImpParams impParams,
          PI.inject $ docFromExpParams isConstLike expParams,
          PI.inject $ docFromDefaultParams docFromGeistDefaultParam defaultParams
        ]

geistComments :: RT.RawGeistF v a -> C
geistComments geist =
  snd (RT.name geist)
    ++ snd (RT.impParams geist)
    ++ snd (RT.expParams geist)
    ++ snd (RT.defaultParams geist)
    ++ fst (RT.cod geist)

docFromImpParams :: SE.Series (RawBinder RawType) -> D.Doc
docFromImpParams impParams =
  if SE.isEmpty impParams
    then D.Nil
    else SE.toDoc $ fmap docFromImpVar impParams

docFromImpVar :: RawBinder RawType -> D.Doc
docFromImpVar (m, k, x, c1, c2, t) =
  docFromParam (m, prefixVarKind k $ docFromName $ N.Bare x, c1, c2, t)

docFromDefaultParamBinders :: SE.Series (RawBinder RawType) -> D.Doc
docFromDefaultParamBinders =
  docFromDefaultParams docFromPiIntroParam

docFromNominalDefaultParam :: (RawBinder RawType, ()) -> D.Doc
docFromNominalDefaultParam =
  docFromPiIntroParam . fst

docFromDefaultParams :: (p -> D.Doc) -> SE.Series p -> D.Doc
docFromDefaultParams docFromGeistDefaultParam defaultParams =
  if SE.isEmpty defaultParams
    then D.Nil
    else SE.toDoc $ fmap docFromGeistDefaultParam defaultParams

docFromExpParams :: Bool -> SE.Series (RawBinder RawType) -> D.Doc
docFromExpParams isConstLike expParams =
  if isConstLike && SE.isEmpty expParams
    then D.Nil
    else SE.toDoc $ fmap docFromPiIntroParam expParams

docFromDefParams :: Bool -> SE.Series (RawBinder RawType) -> D.Doc
docFromDefParams isConstLike expParams =
  if isConstLike && SE.isEmpty expParams
    then D.Nil
    else SE.toDoc $ fmap docFromDefParam expParams

docFromLetBinder :: (a, RP.RawPattern, C, C, RawType) -> D.Doc
docFromLetBinder (m, x, c1, c2, t) = do
  let x' = docFromPattern x
  docFromParam (m, x', c1, c2, t)

typeAnnotOf :: D.Doc -> D.Doc
typeAnnotOf t =
  if D.isMulti [t]
    then D.join [D.text ":", D.line, t]
    else D.join [D.text ": ", t]

docFromName :: N.Name -> D.Doc
docFromName varOrLocator =
  case varOrLocator of
    N.Bare var ->
      if isAnonymousName var
        then D.text "_"
        else D.text var
    N.Dotted {} ->
      D.text $ N.showName varOrLocator
    N.Locator locator ->
      D.text $ Locator.reify locator

docFromMetaName :: N.Name -> D.Doc
docFromMetaName name =
  D.join [docFromName name, D.text "::"]

docFromDestinationMark :: IsDestinationCall -> D.Doc
docFromDestinationMark isDestinationCall =
  if isDestinationCall then D.text "@" else D.Nil

codArrow :: Bool -> T.Text
codArrow isDestinationPassing =
  if isDestinationPassing then "->>" else "->"

lambdaArrow :: Bool -> T.Text
lambdaArrow isDestinationPassing =
  if isDestinationPassing then "=>>" else "=>"

docFromMarkedArg :: RT.MarkedArg RT.RawTerm -> D.Doc
docFromMarkedArg (e, isSourceArg) =
  if isSourceArg
    then D.join [D.text "~", toDoc e]
    else toDoc e

docFromPiElimKeyArgs :: SE.Series (Hint, Key, C, C, RawTerm) -> D.Doc
docFromPiElimKeyArgs kvs = do
  let kvs' = fmap keyArgFromPlain kvs
  SE.toDoc $ fmap docFromKeyArg kvs'

docFromPiElimMarkedKeyArgs :: SE.Series (RT.KeyValueArg RawTerm) -> D.Doc
docFromPiElimMarkedKeyArgs kvs =
  SE.toDoc $ fmap (docFromKeyArg . keyArgFromMarked) kvs

keyArgFromMarked :: RT.KeyValueArg RawTerm -> KeyArg
keyArgFromMarked kv = do
  let (e, isSourceArg) = RT.kvValue kv
  let (kText, c, rhymed, e') =
        keyArgFromPlain (RT.kvHint kv, RT.kvKey kv, RT.kvKeyComment kv, RT.kvValueComment kv, e)
  let kText' = if isSourceArg then "~" <> kText else kText
  case RT.kvPrevValue kv of
    Nothing ->
      (kText', c, rhymed, e')
    Just prevValue -> do
      let nameText = if isAnonymousName (RT.prevValueName prevValue) then "_" else RT.prevValueName prevValue
      let prevText = varKindPrefix (RT.prevValueKind prevValue) <> nameText
      let c' = RT.prevValueKeywordComment prevValue ++ RT.prevValueComment prevValue ++ c
      (kText' <> " as " <> prevText, c', False, e')

varKindPrefix :: VK.VarKind -> T.Text
varKindPrefix k =
  if VK.isMarkedCopy k then "!" else ""

docFromPiElimKeyArgsWithRest :: SE.Series (RT.KeyValueArg RawTerm) -> Maybe (Hint, C, C, RawTerm) -> D.Doc
docFromPiElimKeyArgsWithRest kvs restArg = do
  let restElem = case restArg of
        Nothing ->
          []
        Just (m, c1, c2, e) ->
          [ ( c1,
              RT.KeyValueArg
                { RT.kvHint = m,
                  RT.kvKey = "..",
                  RT.kvKeyComment = [],
                  RT.kvValueComment = c2,
                  RT.kvPrevValue = Nothing,
                  RT.kvValue = (e, False)
                }
            )
          ]
  docFromPiElimMarkedKeyArgs $ kvs {SE.elems = SE.elems kvs ++ restElem}

type Rhymed =
  Bool

type KeyArg =
  (Key, C, Rhymed, RawTerm)

keyArgFromPlain :: (Hint, Key, C, C, RawTerm) -> KeyArg
keyArgFromPlain (_, k, c1, c2, e) =
  case e of
    _ :< Var (N.Bare k')
      | k == k' ->
          (k, c1 ++ c2, True, e)
    _ ->
      (k, c1 ++ c2, False, e)

docFromKeyArg :: KeyArg -> D.Doc
docFromKeyArg (k, c, b, d) = do
  if b
    then attachComment c $ D.text k
    else
      PI.arrange
        [ PI.horizontal $ D.text k,
          PI.horizontal $ D.text ":=",
          pieceFromClauseBody c d
        ]

clauseDocFromIntrospectClause :: (RT.IntrospectClauseKey, C, RawTerm) -> SE.ClauseDoc
clauseDocFromIntrospectClause ((_, mKey), c, body) = do
  let key = D.text $ fromMaybe "default" mKey
  clauseDocFromDoubleArrow (key, c, body)

clauseDocFromTypeIntrospectClause :: (RT.IntrospectClauseKey, C, RawType) -> SE.ClauseDoc
clauseDocFromTypeIntrospectClause ((_, mKey), c, body) = do
  let key = D.text $ fromMaybe "default" mKey
  (PI.arrange [PI.container key], "=>", attachBodyComment c $ docFromType body)

clauseDocFromPatternRow :: RP.RawPatternRow RawTerm -> SE.ClauseDoc
clauseDocFromPatternRow (patArgs, c, body) = do
  let patArgs' = SE.toDoc $ fmap (docFromPattern . snd) patArgs
  clauseDocFromDoubleArrow (patArgs', c, body)

clauseDocFromDoubleArrow :: (D.Doc, C, RawTerm) -> SE.ClauseDoc
clauseDocFromDoubleArrow (dom, c, cod) = do
  (PI.arrange [PI.container dom], "=>", attachBodyComment c $ toDoc cod)

pieceFromClauseBody :: C -> RawTerm -> PI.Piece
pieceFromClauseBody c e = do
  case e of
    _ :< RT.Brace c1 (inner, c2) -> do
      PI.inject $ attachComment c $ docFromBlock' True (c1, (toDoc inner, c2))
    _ -> do
      let baseDoc = toDoc e
      if D.isMulti [baseDoc]
        then PI.inject $ docFromBlock' True (c, (baseDoc, []))
        else PI.inject $ attachComment c $ toDoc e

docFromPattern :: RP.RawPattern -> D.Doc
docFromPattern pat = do
  case pat of
    RP.Var k name ->
      prefixVarKind k $ docFromName name
    RP.Cons name c impBinders args -> do
      let name' = D.join [docFromName name, maybe D.Nil docFromPatternImpBinders impBinders]
      case args of
        RP.Paren patList -> do
          let patList' = SE.toHeadDoc $ fmap (docFromMarkedPattern . snd) patList
          D.join [attachComment c name', patList']
        RP.Of kvs -> do
          let kvs' = SE.toHeadDoc $ fmap docFromPatternKeyValue kvs
          D.join [attachComment c name', kvs']
        RP.Omitted ->
          attachComment c name'
    RP.RuneIntro r ->
      D.text $ "`" <> T.replace "`" "\\`" (RU.asText r) <> "`"

docFromPatternImpBinders :: RP.ImpBinders -> D.Doc
docFromPatternImpBinders impBinders =
  SE.toDoc $ flip fmap impBinders $ \(_, x) ->
    if isAnonymousName x
      then D.text "_"
      else D.text x

docFromMarkedPattern :: RP.MarkedPattern -> D.Doc
docFromMarkedPattern (pat, isSourceArg) =
  prefixSourceMark isSourceArg $ docFromPattern pat

docFromPatternKeyValue :: (Key, (Hint, C, RP.MarkedPattern)) -> D.Doc
docFromPatternKeyValue (k, (_, c, (v, isSourceArg))) = do
  let keyDoc = attachComment c $ prefixSourceMark isSourceArg $ D.text k
  case v of
    RP.Var varKind (N.Bare k')
      | varKind == VK.normal,
        k == k' ->
          keyDoc
    _ ->
      PI.arrange
        [ PI.inject keyDoc,
          PI.clauseDelimiter $ D.text ":=",
          PI.inject $ docFromPattern v
        ]

prefixSourceMark :: IsSourceArg -> D.Doc -> D.Doc
prefixSourceMark isSourceArg doc =
  if isSourceArg then D.join [D.text "+", doc] else doc

docFromImpArgs :: Maybe (SE.Series RawType) -> D.Doc
docFromImpArgs =
  maybe D.Nil (SE.toDoc . fmap docFromType)

attachComment :: C -> D.Doc -> D.Doc
attachComment c doc =
  D.join [C.toHoistedDoc c, doc]

attachLeadingComment :: C -> D.Doc -> D.Doc
attachLeadingComment c doc =
  D.join [C.toDoc c, doc]

attachBodyComment :: C -> D.Doc -> D.Doc
attachBodyComment c doc =
  D.join [C.toBreakingDoc c, doc]

docFromMagicArgs :: Maybe C -> [EL D.Doc] -> D.Doc
docFromMagicArgs mc args =
  SE.toDoc $ attachOptionalComment mc $ SE.fromListWithComment (Just SE.Paren) SE.Comma args

attachOptionalComment :: Maybe C -> SE.Series a -> SE.Series a
attachOptionalComment mc se =
  case mc of
    Nothing ->
      se
    Just c ->
      se
        { SE.trailingComment = SE.trailingComment se ++ c,
          SE.hasOptionalSeparator = True
        }
