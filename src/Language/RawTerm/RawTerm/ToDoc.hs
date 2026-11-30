{- HLINT ignore "Use list comprehension" -}

module Language.RawTerm.RawTerm.ToDoc
  ( toDoc,
    typeToDoc,
    nameToDoc,
    decodeParams',
    decodeConsParamsMaybe,
    decodeImpParams,
    decodeDef,
    defaultParamToDoc,
    decodeTypeDef,
    decGeist,
    decGeistSimple,
    attachComment,
    attachLeadingComment,
    nominalDefaultParamToDoc,
  )
where

import Control.Comonad.Cofree
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import Language.Common.Attr.Data qualified as AttrD
import Language.Common.CallSite (IsDestCall, IsSourceArg)
import Language.Common.CodeVariant qualified as CV
import Language.Common.Const (isHoleName)
import Language.Common.DataInfo (FieldHint (..))
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.ExternalName qualified as EN
import Language.Common.LocalDefKind qualified as LDK
import Language.Common.Rune qualified as RU
import Language.Common.VarKind qualified as VK
import Language.RawTerm.Key
import Language.RawTerm.Locator qualified as Locator
import Language.RawTerm.Name qualified as N
import Language.RawTerm.NecessityVariant (showNecessityVariant)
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
      nameToDoc varOrLocator
    _ :< VarGlobal dd _ ->
      D.text $ DD.reify dd -- unreachable
    _ :< PiIntro c def -> do
      decodeLambda c def
    _ :< PiIntroFunction c def -> do
      decodeDef (maybe D.Nil D.text) defaultParamToDoc "function" c def
    _ :< PiElim e c1 mImpArgs isDestCall c2 expArgs c3 mDefaultArgs -> do
      PI.arrange
        [ PI.inject $ attachComment (c1 ++ c2 ++ c3) $ D.join [toDoc e, destMarkToDoc isDestCall],
          PI.inject $ decodeImpArgs mImpArgs,
          PI.inject $ SE.decodeHorizontallyIfPossible $ fmap markedArgToDoc expArgs,
          PI.inject $ maybe D.Nil decPiElimKey mDefaultArgs
        ]
    _ :< PiElimImplicit name c impArgs -> do
      PI.arrange
        [ PI.inject $ attachComment c $ nameToDoc name,
          PI.inject $ decodeImpArgs $ Just impArgs
        ]
    _ :< PiElimByKey name c mImpArgs isDestCall c2 kvs restArg -> do
      PI.arrange
        [ PI.inject $ attachComment (c ++ c2) $ D.join [nameToDoc name, destMarkToDoc isDestCall],
          PI.inject $ decodeImpArgs mImpArgs,
          PI.inject $ decPiElimKeyWithRest kvs restArg
        ]
    _ :< PiElimRule name c es -> do
      PI.arrange
        [ PI.inject $ attachComment c $ metaNameToDoc name,
          PI.inject $ SE.decodeHorizontallyIfPossible $ fmap toDoc es
        ]
    _ :< PiElimMeta name c mImpArgs c2 es c3 mDefaultArgs -> do
      PI.arrange
        [ PI.inject $ attachComment (c ++ c2 ++ c3) $ metaNameToDoc name,
          PI.inject $ decodeImpArgs mImpArgs,
          PI.inject $ SE.decodeHorizontallyIfPossible $ fmap toDoc es,
          PI.inject $ maybe D.Nil decPiElimKey mDefaultArgs
        ]
    _ :< PiElimMetaByKey name c mImpArgs c2 kvs -> do
      PI.arrange
        [ PI.inject $ attachComment (c ++ c2) $ metaNameToDoc name,
          PI.inject $ decodeImpArgs mImpArgs,
          PI.inject $ decPiElimKey kvs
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
              PI.bareSeries $ attachComment c $ SE.decode $ fmap toDoc es
            ],
          SE.decode' $ fmap decodePatternRow patternRowList
        ]
    m :< BoxIntro c1 c2 vs (e, c3) -> do
      PI.arrange $
        [PI.horizontal $ attachComment c1 $ D.text "box"]
          ++ decodeQuoteVarList vs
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
      let keyword = showNecessityVariant nv
      D.join
        [ PI.arrange $
            [ PI.beforeBareSeries $ D.text keyword,
              PI.bareSeries $ D.join [attachComment c1 $ letBinderToDoc mxt, C.decode c2]
            ]
              ++ decodeNoeticVarList noeticVarList,
          PI.arrange
            [ PI.beforeBareSeries $ D.text "=",
              decodeLetBody c3 e
            ],
          D.line,
          attachLeadingComment (c4 ++ c5) $ toDoc cont
        ]
    m :< CodeIntro codeVariant c1 c2 (e, c3) -> do
      PI.arrange
        [ PI.horizontal $ attachComment c1 $ D.text (CV.toKeyword codeVariant),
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
          PI.inject $ decodeBrace' False c2 (typeToDoc ty) c3
        ]
    _ :< TauElim c1 (_, k, x, c2) c3 e1 c4 _ c5 e2 _ -> do
      D.join
        [ PI.arrange
            [ PI.beforeBareSeries $ D.text "unpack-type",
              PI.bareSeries $ attachComment (c1 ++ c2) $ prefixUnsafeTypeAttrs k $ nameToDoc $ N.Bare x
            ],
          PI.arrange
            [ PI.beforeBareSeries $ D.text "=",
              decodeLetBody c3 e1
            ],
          D.line,
          attachLeadingComment (c4 ++ c5) $ toDoc e2
        ]
    _ :< Embody e ->
      D.join [D.text "*", toDoc e]
    _ :< Let letKind c1 mxt c2 c3 e c4 _ c5 cont _ -> do
      D.join
        [ PI.arrange
            [ PI.beforeBareSeries $ D.text $ RT.decodeLetKind letKind,
              PI.bareSeries $ D.join [attachComment c1 $ letBinderToDoc mxt, C.decode c2]
            ],
          PI.arrange
            [ PI.beforeBareSeries $ D.text "=",
              decodeLetBody c3 e
            ],
          D.line,
          attachLeadingComment (c4 ++ c5) $ toDoc cont
        ]
    _ :< LetOn letKind c1 mxt c2 noeticVarList c3 e c4 _ c5 cont _ -> do
      D.join
        [ PI.arrange $
            [ PI.beforeBareSeries $ D.text $ RT.decodeLetKind letKind,
              PI.bareSeries $ D.join [attachComment c1 $ letBinderToDoc mxt, C.decode c2]
            ]
              ++ decodeNoeticVarList noeticVarList,
          PI.arrange
            [ PI.beforeBareSeries $ D.text "=",
              decodeLetBody c3 e
            ],
          D.line,
          attachLeadingComment (c4 ++ c5) $ toDoc cont
        ]
    _ :< LetRec kind c1 def c2 _ c3 cont _ -> do
      D.join
        [ decodeDef (nameToDoc . N.Bare) defaultParamToDoc (LDK.keyword kind) c1 def,
          D.text ";",
          C.decode c2,
          D.line,
          attachLeadingComment c3 $ toDoc cont
        ]
    _ :< Pin c1 mxt c2 noeticVarList c3 e1 c4 _ c5 e2 _ -> do
      D.join
        [ PI.arrange $
            [ PI.beforeBareSeries $ D.text "pin",
              PI.bareSeries $ D.join [attachComment c1 $ piIntroParamToDoc mxt, C.decode c2]
            ]
              ++ decodeNoeticVarList noeticVarList,
          PI.arrange
            [ PI.beforeBareSeries $ D.text "=",
              decodeLetBody c3 e1
            ],
          D.line,
          attachLeadingComment (c4 ++ c5) $ toDoc e2
        ]
    _ :< Invoke c1 tropeNames c2 body -> do
      D.join
        [ PI.arrange
            [ PI.beforeBareSeries $ attachComment c1 $ D.text "invoke",
              PI.bareSeriesWithoutSpace $ SE.decodeHorizontallyIfPossible $ fmap (nameToDoc . snd) tropeNames,
              PI.inject $ D.text ";",
              PI.inject $ C.decode c2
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
              decodeMagicArgs
                mc
                [ RT.mapEL typeToDoc from,
                  RT.mapEL typeToDoc to,
                  RT.mapEL toDoc e
                ]
            ]
        Store c1 t value pointer mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic store",
              decodeMagicArgs
                mc
                [ RT.mapEL typeToDoc t,
                  RT.mapEL toDoc value,
                  RT.mapEL toDoc pointer
                ]
            ]
        Load c1 t pointer mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic load",
              decodeMagicArgs
                mc
                [ RT.mapEL typeToDoc t,
                  RT.mapEL toDoc pointer
                ]
            ]
        Shift c1 pointer offset mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic shift",
              decodeMagicArgs mc [RT.mapEL toDoc pointer, RT.mapEL toDoc offset]
            ]
        Alloca c1 t size mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic alloca",
              decodeMagicArgs
                mc
                [ RT.mapEL typeToDoc t,
                  RT.mapEL toDoc size
                ]
            ]
        Calloc c1 num size mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic calloc",
              decodeMagicArgs mc [RT.mapEL toDoc num, RT.mapEL toDoc size]
            ]
        Malloc c1 size mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic malloc",
              decodeMagicArgs mc [RT.mapEL toDoc size]
            ]
        MallocOpaque c1 size mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic malloc-opaque",
              decodeMagicArgs mc [RT.mapEL toDoc size]
            ]
        Realloc c1 ptr size mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic realloc",
              decodeMagicArgs mc [RT.mapEL toDoc ptr, RT.mapEL toDoc size]
            ]
        Free c1 ptr mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic free",
              decodeMagicArgs mc [RT.mapEL toDoc ptr]
            ]
        External c1 _ funcName c2 args varArgsOrNone -> do
          let args' = SE.decode $ fmap toDoc args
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
                  PI.inject $ attachComment c3 $ SE.decode $ fmap varArgToDoc varArgs
                ]
        Global c1 _ name -> do
          attachComment (c ++ c1) $ D.text $ "magic external " <> EN.reify name
        OpaqueValue c1 (c2, (e, c3)) -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic opaque-value ",
              decodeBrace True c2 e c3
            ]
        CallType c1 func arg1 arg2 arg3 mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic call-type",
              decodeMagicArgs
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
              decodeMagicArgs mc [(c1, (typeToDoc e, c2))]
            ]
        EqType c0 (c1, (t1, c2)) (c3, (t2, c4)) mc -> do
          D.join
            [ attachComment (c ++ c0) $ D.text "magic eq-type",
              decodeMagicArgs
                mc
                [ (c1, (typeToDoc t1, c2)),
                  (c3, (typeToDoc t2, c4))
                ]
            ]
        ShowType c1 (c2, (typeExpr, c3)) mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic show-type",
              decodeMagicArgs mc [(c2, (typeToDoc typeExpr, c3))]
            ]
        TextCons c1 (c2, (rune, c3)) (c4, (text, c5)) mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic text-cons",
              decodeMagicArgs
                mc
                [ (c2, (toDoc rune, c3)),
                  (c4, (toDoc text, c5))
                ]
            ]
        TextUncons c1 (c2, (text, c3)) mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic text-uncons",
              decodeMagicArgs mc [(c2, (toDoc text, c3))]
            ]
        MakeSwitch c1 key fallback clauses mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic make-switch",
              decodeMagicArgs
                mc
                [ RT.mapEL toDoc key,
                  RT.mapEL toDoc fallback,
                  RT.mapEL toDoc clauses
                ]
            ]
        FreeVariables c1 (c2, (code, c3)) mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic free-variables",
              decodeMagicArgs mc [(c2, (toDoc code, c3))]
            ]
        CompileError c1 (c2, (msg, c3)) mc -> do
          D.join
            [ attachComment (c ++ c1) $ D.text "magic compile-error",
              decodeMagicArgs mc [(c2, (toDoc msg, c3))]
            ]
        GetOriginFileName c1 c2 -> do
          D.join
            [ attachComment (c ++ c1 ++ c2) $ D.text "magic get-origin-file-name",
              SE.decode $ SE.fromListWithComment (Just SE.Paren) SE.Comma ([] :: [(C, (D.Doc, C))])
            ]
        GetOriginLine c1 c2 -> do
          D.join
            [ attachComment (c ++ c1 ++ c2) $ D.text "magic get-origin-line",
              SE.decode $ SE.fromListWithComment (Just SE.Paren) SE.Comma ([] :: [(C, (D.Doc, C))])
            ]
        GetOriginColumn c1 c2 -> do
          D.join
            [ attachComment (c ++ c1 ++ c2) $ D.text "magic get-origin-column",
              SE.decode $ SE.fromListWithComment (Just SE.Paren) SE.Comma ([] :: [(C, (D.Doc, C))])
            ]
    _ :< Annotation {} -> do
      D.text "<annot>"
    _ :< If ifClause elseIfClauseList elseBody -> do
      let ifClause' = decodeKeywordClause "if" $ mapKeywordClause toDoc ifClause
      let elseIfClauseList' = map (decodeKeywordClause "else-if" . mapKeywordClause toDoc) elseIfClauseList
      let elseBody' = decodeBlock $ RT.mapEL toDoc elseBody
      D.join
        [ PI.arrange
            [ PI.horizontal ifClause',
              PI.horizontal $ D.intercalate (D.text " ") elseIfClauseList'
            ],
          PI.arrange
            [ PI.horizontal $ D.text "else",
              PI.inject elseBody'
            ]
        ]
    _ :< When whenClause -> do
      decodeKeywordClause "when" $ mapKeywordClause toDoc whenClause
    _ :< With withClause -> do
      decodeKeywordClause "with" $ mapKeywordClause toDoc withClause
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
          PI.inject $ SE.decode' $ fmap decodeIntrospectClause clauseList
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
      decodeBrace False c1 e c2
    _ :< Int i ->
      D.text $ T.pack (show i)

typeToDoc :: RawType -> D.Doc
typeToDoc ty =
  case ty of
    _ :< Tau ->
      D.text "type"
    _ :< TypeHole {} ->
      D.text "_"
    _ :< TyVar name ->
      nameToDoc name
    _ :< TyApp t c args ->
      PI.arrange
        [ PI.inject $ typeToDoc t,
          PI.inject $ attachComment c $ SE.decodeHorizontallyIfPossible $ fmap typeToDoc args
        ]
    _ :< Pi (impParams, c1) (expParams, c3) (defaultParams, c2) piKind c cod _ -> do
      let hasDefault = not (SE.isEmpty defaultParams)
      let expParamsBase = SE.decode $ fmap (piParamToDoc (anyNamedBinder $ SE.extract expParams)) expParams
      let defaultParamsBase = decodeDefaultParamBinders defaultParams
      let expParamsWithImp = attachComment c1 expParamsBase
      let defaultParamsWithExpComment =
            if hasDefault
              then attachComment c3 defaultParamsBase
              else defaultParamsBase
      let cArrow =
            (if hasDefault then [] else c3) ++ c2
      PI.arrange
        [ PI.container $ decodeImpParams impParams,
          PI.container expParamsWithImp,
          PI.container defaultParamsWithExpComment,
          PI.delimiter $ attachComment cArrow $ D.text (codArrow (isDestPassingPiKind piKind)),
          PI.inject $ attachComment c $ typeToDoc cod
        ]
    _ :< Data (AttrD.Attr {isConstLike}) dataName es -> do
      let base = D.text $ DD.reify dataName
      if isConstLike
        then base
        else
          PI.arrange
            [ PI.inject base,
              PI.inject $ SE.decodeHorizontallyIfPossible $ typeToDoc <$> SE.fromList' es
            ]
    _ :< Box t -> do
      D.join [D.text "^", typeToDoc t]
    _ :< BoxNoema t ->
      D.join [D.text "&", typeToDoc t]
    _ :< Embed t ->
      D.join [D.text "$", typeToDoc t]
    _ :< Code t -> do
      D.join [D.text "'", typeToDoc t]
    _ :< Rune ->
      D.text "rune"
    _ :< Pointer ->
      D.text "pointer"
    _ :< Void ->
      D.text "void"
    _ :< Option t ->
      D.join [D.text "?", typeToDoc t]
    _ :< TyBrace c1 (t, c2) -> do
      decodeBrace' False c1 (typeToDoc t) c2
    _ :< TyIntrospect c1 key c2 clauseList -> do
      PI.arrange
        [ PI.horizontal $ attachComment (c1 ++ c2) $ D.text "introspect",
          PI.horizontal $ D.text key,
          PI.inject $ SE.decode' $ fmap decodeTypeIntrospectClause clauseList
        ]

decodeDef :: (a -> D.Doc) -> ((RawBinder RawType, v) -> D.Doc) -> T.Text -> C -> RT.RawDefF v a -> D.Doc
decodeDef nameDecoder defaultParamDecoder keyword c def = do
  attachComment c $
    D.join
      [ D.text keyword,
        D.text " ",
        decGeist nameDecoder defaultParamDecoder $ RT.geist def,
        D.text " ",
        decodeBlock (RT.leadingComment def, (toDoc $ RT.body def, RT.trailingComment def))
      ]

decodeLambda :: C -> RT.FuncInfo -> D.Doc
decodeLambda c def = do
  let geist = RT.geist def
  attachComment c $
    PI.arrange
      [ PI.horizontal $ decGeistSimple (const D.Nil) defaultParamToDoc geist,
        PI.horizontal $ D.text (lambdaArrow (RT.isDestPassing geist)),
        PI.inject $ decodeBlock (RT.leadingComment def, (toDoc $ RT.body def, RT.trailingComment def))
      ]

decodeTypeDef :: (a -> D.Doc) -> T.Text -> C -> RT.RawTypeDef a -> D.Doc
decodeTypeDef nameDecoder keyword c def = do
  attachComment c $
    D.join
      [ D.text keyword,
        D.text " ",
        decGeistSimple nameDecoder defaultParamToDoc $ RT.typeGeist def,
        D.text " ",
        decodeBlock (RT.typeLeadingComment def, (typeToDoc $ RT.typeBody def, RT.typeTrailingComment def))
      ]

decodeKeywordClause :: T.Text -> KeywordClause D.Doc -> D.Doc
decodeKeywordClause k ((c1, (cond, c2)), body) = do
  D.join
    [ PI.arrange
        [ PI.beforeBareSeries $ D.text k,
          PI.bareSeries $ D.join [attachComment c1 cond, C.decodeHoisted c2]
        ],
      decodeBlock body
    ]

decodeLetBody :: C -> RawTerm -> PI.Piece
decodeLetBody c1 e = do
  case e of
    _ :< Brace c2 (e', c3) -> do
      let block = decodeBlock (c2, (toDoc e', c3))
      PI.inject $ D.join [D.text " ", attachComment c1 block, D.text ";"]
    _ ->
      PI.letBody $ D.join [attachBodyComment c1 $ toDoc e, D.text ";"]

decodeBlock :: EL D.Doc -> D.Doc
decodeBlock (c1, (body, c2)) = do
  D.join
    [ D.text "{",
      D.nest D.indent $ D.join [D.line, attachLeadingComment c1 body, C.decode c2],
      D.line,
      D.text "}"
    ]

decodeConsParamsMaybe :: Maybe (SE.Series (FieldHint, RawBinder RawType)) -> D.Doc
decodeConsParamsMaybe mParams =
  case mParams of
    Nothing ->
      D.Nil
    Just params ->
      SE.decode $ fmap (consParamToDoc (anyNamedBinder $ map snd $ SE.extract params)) params

consParamToDoc :: Bool -> (FieldHint, RawBinder RawType) -> D.Doc
consParamToDoc anyNamed (_, binder) =
  piParamToDoc anyNamed binder

decodeParams' :: Params RawType -> D.Doc
decodeParams' (series, c) =
  attachComment c $ decodeBinder' series

anyNamedBinder :: [RawBinder RawType] -> Bool
anyNamedBinder =
  any (\(_, _, x, _, _, _) -> not (isHoleName x))

decodeBinder' :: SE.Series (RawBinder RawType) -> D.Doc
decodeBinder' series =
  SE.decode $ fmap piIntroParamToDoc series

decodeNoeticVar :: (Hint, VK.VarKind, RawIdent) -> D.Doc
decodeNoeticVar (_, k, v) =
  prefixVarKind k $ nameToDoc $ N.Bare v

decodeNoeticVarList :: SE.Series (Hint, VK.VarKind, RawIdent) -> [PI.Piece]
decodeNoeticVarList vs =
  if SE.isEmpty vs
    then []
    else
      [ PI.beforeBareSeries $ D.text "on",
        PI.bareSeries $ SE.decode $ fmap decodeNoeticVar vs
      ]

decodeQuoteVarList :: SE.Series (Hint, VK.VarKind, RawIdent) -> [PI.Piece]
decodeQuoteVarList vs =
  if SE.isEmpty vs
    then []
    else [PI.horizontal $ SE.decode $ fmap decodeNoeticVar vs]

piParamToDoc :: Bool -> RawBinder RawType -> D.Doc
piParamToDoc anyNamed (m, k, x, c1, c2, t) = do
  let t' = typeToDoc t
  if isHoleName x && not anyNamed && not (VK.isExp k)
    then attachComment (c1 ++ c2) $ prefixVarKind k t'
    else do
      let nameDoc = if isHoleName x then D.text "_" else D.text x
      paramToDoc' (m, prefixVarKind k nameDoc, c1, c2, t')

piIntroParamToDoc :: RawBinder RawType -> D.Doc
piIntroParamToDoc (m, k, x, c1, c2, t) = do
  let x' = prefixVarKind k $ nameToDoc $ N.Bare x
  paramToDoc (m, x', c1, c2, t)

defParamToDoc :: RawBinder RawType -> D.Doc
defParamToDoc (m, k, x, c1, c2, t) = do
  let x' = prefixVarKind k $ nameToDoc $ N.Bare x
  paramToDoc' (m, x', c1, c2, typeToDoc t)

defaultParamToDoc :: (RawBinder RawType, RawTerm) -> D.Doc
defaultParamToDoc ((m, k, x, c1, c2, t), defaultValue) = do
  let x' = prefixVarKind k $ nameToDoc $ N.Bare x
  let baseParam = paramToDoc (m, x', c1, c2, t)
  D.join [baseParam, D.text " := ", toDoc defaultValue]

varArgToDoc :: VarArg -> D.Doc
varArgToDoc (_, t, c1, e) = do
  D.join [attachComment c1 $ typeToDoc t, D.text " ", toDoc e]

paramToDoc :: (a, D.Doc, C, C, RawType) -> D.Doc
paramToDoc (m, x, c1, c2, t) = do
  case t of
    _ :< TypeHole {} ->
      attachComment (c1 ++ c2) x
    _ -> do
      paramToDoc' (m, x, c1, c2, typeToDoc t)

paramToDoc' :: (a, D.Doc, C, C, D.Doc) -> D.Doc
paramToDoc' (_, x, c1, c2, t) = do
  PI.arrange
    [ PI.parameter $ attachComment c1 x,
      PI.inject $ typeAnnotOf $ attachComment c2 t
    ]

prefixUnsafeTypeAttrs :: VK.VarKind -> D.Doc -> D.Doc
prefixUnsafeTypeAttrs k doc = do
  let attrPrefixes = map (\attr -> D.text (VK.reifyUnsafeAttr attr <> " ")) (VK.attrList k)
  D.join $ attrPrefixes ++ [doc]

prefixVarKind :: VK.VarKind -> D.Doc -> D.Doc
prefixVarKind k doc = do
  let named = if VK.isExp k then D.join [D.text "!", doc] else doc
  let marked = if VK.isSource k then D.join [D.text "+", named] else named
  let attrPrefixes = map (\attr -> D.text (VK.reifyAttr attr <> " ")) (VK.attrList k)
  D.join $ attrPrefixes ++ [marked]

isDestPassingPiKind :: RT.RawPiKind -> Bool
isDestPassingPiKind piKind =
  case piKind of
    RT.PiNormal ->
      False
    RT.PiDestPass ->
      True
    RT.PiDataIntro ->
      False

decGeist :: (a -> D.Doc) -> ((RawBinder RawType, v) -> D.Doc) -> RT.RawGeistF v a -> D.Doc
decGeist
  nameDecoder
  defaultParamDecoder
  geist@( RT.RawGeist
            { name = (name, _),
              impParams = (impParams, _),
              defaultParams = (defaultParams, _),
              expParams = (expParams, _),
              cod = (_, cod),
              isConstLike,
              isDestPassing
            }
          ) = do
    let codDelim =
          if isConstLike
            then PI.horizontal $ D.text ":"
            else PI.delimiterArrow $ D.text (codArrow isDestPassing)
    attachComment (geistComments geist) $
      PI.arrange
        [ PI.inject $ nameDecoder name,
          PI.inject $ decodeImpParams impParams,
          PI.inject $ decodeDefParams isConstLike expParams,
          PI.inject $ decodeDefaultParams defaultParamDecoder defaultParams,
          codDelim,
          PI.inject $ typeToDoc cod
        ]

decGeistSimple :: (a -> D.Doc) -> ((RawBinder RawType, v) -> D.Doc) -> RT.RawGeistF v a -> D.Doc
decGeistSimple
  nameDecoder
  defaultParamDecoder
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
        [ PI.inject $ nameDecoder name,
          PI.inject $ decodeImpParams impParams,
          PI.inject $ decodeExpParams isConstLike expParams,
          PI.inject $ decodeDefaultParams defaultParamDecoder defaultParams
        ]

geistComments :: RT.RawGeistF v a -> C
geistComments geist =
  snd (RT.name geist)
    ++ snd (RT.impParams geist)
    ++ snd (RT.expParams geist)
    ++ snd (RT.defaultParams geist)
    ++ fst (RT.cod geist)

decodeImpParams :: SE.Series (RawBinder RawType) -> D.Doc
decodeImpParams impParams =
  if SE.isEmpty impParams
    then D.Nil
    else SE.decode $ fmap decodeImpVar impParams

decodeImpVar :: RawBinder RawType -> D.Doc
decodeImpVar (m, k, x, c1, c2, t) =
  paramToDoc (m, prefixVarKind k $ nameToDoc $ N.Bare x, c1, c2, t)

decodeDefaultParamBinders :: SE.Series (RawBinder RawType) -> D.Doc
decodeDefaultParamBinders =
  decodeDefaultParams piIntroParamToDoc

nominalDefaultParamToDoc :: (RawBinder RawType, ()) -> D.Doc
nominalDefaultParamToDoc =
  piIntroParamToDoc . fst

decodeDefaultParams :: (p -> D.Doc) -> SE.Series p -> D.Doc
decodeDefaultParams defaultParamDecoder defaultParams =
  if SE.isEmpty defaultParams
    then D.Nil
    else SE.decode $ fmap defaultParamDecoder defaultParams

decodeExpParams :: Bool -> SE.Series (RawBinder RawType) -> D.Doc
decodeExpParams isConstLike expParams =
  if isConstLike && SE.isEmpty expParams
    then D.Nil
    else SE.decode $ fmap piIntroParamToDoc expParams

decodeDefParams :: Bool -> SE.Series (RawBinder RawType) -> D.Doc
decodeDefParams isConstLike expParams =
  if isConstLike && SE.isEmpty expParams
    then D.Nil
    else SE.decode $ fmap defParamToDoc expParams

letBinderToDoc :: (a, RP.RawPattern, C, C, RawType) -> D.Doc
letBinderToDoc (m, x, c1, c2, t) = do
  let x' = decodePattern x
  paramToDoc (m, x', c1, c2, t)

typeAnnotOf :: D.Doc -> D.Doc
typeAnnotOf t =
  if D.isMulti [t]
    then D.join [D.text ":", D.line, t]
    else D.join [D.text ": ", t]

nameToDoc :: N.Name -> D.Doc
nameToDoc varOrLocator =
  case varOrLocator of
    N.Bare var ->
      if isHoleName var
        then D.text "_"
        else D.text var
    N.Dotted {} ->
      D.text $ N.showName varOrLocator
    N.Locator locator ->
      D.text $ Locator.reify locator

metaNameToDoc :: N.Name -> D.Doc
metaNameToDoc name =
  D.join [nameToDoc name, D.text "::"]

destMarkToDoc :: IsDestCall -> D.Doc
destMarkToDoc isDestCall =
  if isDestCall then D.text "@" else D.Nil

codArrow :: Bool -> T.Text
codArrow isDestPassing =
  if isDestPassing then "->>" else "->"

lambdaArrow :: Bool -> T.Text
lambdaArrow isDestPassing =
  if isDestPassing then "=>>" else "=>"

markedArgToDoc :: RT.MarkedArg RT.RawTerm -> D.Doc
markedArgToDoc (e, isSourceArg) =
  if isSourceArg
    then D.join [D.text "~", toDoc e]
    else toDoc e

decPiElimKey :: SE.Series (Hint, Key, C, C, RawTerm) -> D.Doc
decPiElimKey kvs = do
  let kvs' = fmap decPiElimKeyItem kvs
  SE.decode $ fmap decPiElimKeyItem' kvs'

decPiElimMarkedKey :: SE.Series (RT.KeyValueArg RawTerm) -> D.Doc
decPiElimMarkedKey kvs =
  SE.decode $ fmap (decPiElimKeyItem' . decPiElimMarkedKeyItem) kvs

decPiElimMarkedKeyItem :: RT.KeyValueArg RawTerm -> (Key, C, Rhymed, RawTerm)
decPiElimMarkedKeyItem kv = do
  let (e, isSourceArg) = RT.kvValue kv
  let (kText, c, rhymed, e') =
        decPiElimKeyItem (RT.kvLoc kv, RT.kvKey kv, RT.kvKeyComment kv, RT.kvValueComment kv, e)
  let kText' = if isSourceArg then "~" <> kText else kText
  case RT.kvPrevValue kv of
    Nothing ->
      (kText', c, rhymed, e')
    Just prevValue -> do
      let nameText = if isHoleName (RT.prevValueName prevValue) then "_" else RT.prevValueName prevValue
      let prevText = varKindPrefix (RT.prevValueKind prevValue) <> nameText
      let c' = RT.prevValueKeywordComment prevValue ++ RT.prevValueComment prevValue ++ c
      (kText' <> " as " <> prevText, c', False, e')

varKindPrefix :: VK.VarKind -> T.Text
varKindPrefix k =
  if VK.isExp k then "!" else ""

decPiElimKeyWithRest :: SE.Series (RT.KeyValueArg RawTerm) -> Maybe (Hint, C, C, RawTerm) -> D.Doc
decPiElimKeyWithRest kvs restArg = do
  let restElem = case restArg of
        Nothing ->
          []
        Just (m, c1, c2, e) ->
          [ ( c1,
              RT.KeyValueArg
                { RT.kvLoc = m,
                  RT.kvKey = "..",
                  RT.kvKeyComment = [],
                  RT.kvValueComment = c2,
                  RT.kvPrevValue = Nothing,
                  RT.kvValue = (e, False)
                }
            )
          ]
  decPiElimMarkedKey $ kvs {SE.elems = SE.elems kvs ++ restElem}

type Rhymed =
  Bool

decPiElimKeyItem :: (Hint, Key, C, C, RawTerm) -> (Key, C, Rhymed, RawTerm)
decPiElimKeyItem (_, k, c1, c2, e) =
  case e of
    _ :< Var (N.Bare k')
      | k == k' ->
          (k, c1 ++ c2, True, e)
    _ ->
      (k, c1 ++ c2, False, e)

decPiElimKeyItem' :: (Key, C, Rhymed, RawTerm) -> D.Doc
decPiElimKeyItem' (k, c, b, d) = do
  if b
    then attachComment c $ D.text k
    else
      PI.arrange
        [ PI.horizontal $ D.text k,
          PI.horizontal $ D.text ":=",
          decodeClauseBody c d
        ]

decodeIntrospectClause :: (RT.IntrospectClauseKey, C, RawTerm) -> (D.Doc, T.Text, D.Doc)
decodeIntrospectClause ((_, mKey), c, body) = do
  let key = D.text $ fromMaybe "default" mKey
  decodeDoubleArrowClause (key, c, body)

decodeTypeIntrospectClause :: (RT.IntrospectClauseKey, C, RawType) -> (D.Doc, T.Text, D.Doc)
decodeTypeIntrospectClause ((_, mKey), c, body) = do
  let key = D.text $ fromMaybe "default" mKey
  (PI.arrange [PI.container key], "=>", attachBodyComment c $ typeToDoc body)

decodePatternRow :: RP.RawPatternRow RawTerm -> (D.Doc, T.Text, D.Doc)
decodePatternRow (patArgs, c, body) = do
  let patArgs' = SE.decode $ fmap (decodePattern . snd) patArgs
  decodeDoubleArrowClause (patArgs', c, body)

decodeDoubleArrowClause :: (D.Doc, C, RawTerm) -> (D.Doc, T.Text, D.Doc)
decodeDoubleArrowClause (dom, c, cod) = do
  (PI.arrange [PI.container dom], "=>", attachBodyComment c $ toDoc cod)

decodeClauseBody :: C -> RawTerm -> PI.Piece
decodeClauseBody c e = do
  case e of
    _ :< RT.Brace c1 (inner, c2) -> do
      PI.inject $ attachComment c $ decodeBrace True c1 inner c2
    _ -> do
      let baseDoc = toDoc e
      if D.isMulti [baseDoc]
        then PI.inject $ decodeBrace' True c baseDoc []
        else PI.inject $ attachComment c $ toDoc e

decodePattern :: RP.RawPattern -> D.Doc
decodePattern pat = do
  case pat of
    RP.Var k name ->
      prefixVarKind k $ nameToDoc name
    RP.Cons name c impBinders args -> do
      let name' = D.join [nameToDoc name, maybe D.Nil decodePatternImpBinders impBinders]
      case args of
        RP.Paren patList -> do
          let patList' = SE.decodeInHead $ fmap (decodeMarkedPattern . snd) patList
          D.join [attachComment c name', patList']
        RP.Of kvs -> do
          let kvs' = SE.decodeInHead $ fmap decodePatternKeyValue kvs
          D.join [attachComment c name', kvs']
        RP.Omitted ->
          attachComment c name'
    RP.RuneIntro r ->
      D.text $ "`" <> T.replace "`" "\\`" (RU.asText r) <> "`"

decodePatternImpBinders :: RP.ImpBinders -> D.Doc
decodePatternImpBinders impBinders =
  SE.decode $ flip fmap impBinders $ \(_, x) ->
    if isHoleName x
      then D.text "_"
      else D.text x

decodeMarkedPattern :: RP.MarkedPattern -> D.Doc
decodeMarkedPattern (pat, isSourceArg) =
  prefixSourceMark isSourceArg $ decodePattern pat

decodePatternKeyValue :: (Key, (Hint, C, RP.MarkedPattern)) -> D.Doc
decodePatternKeyValue (k, (_, c, (v, isSourceArg))) = do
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
          PI.inject $ decodePattern v
        ]

prefixSourceMark :: IsSourceArg -> D.Doc -> D.Doc
prefixSourceMark isSourceArg doc =
  if isSourceArg then D.join [D.text "+", doc] else doc

decodeImpArgs :: Maybe (SE.Series RawType) -> D.Doc
decodeImpArgs =
  maybe D.Nil (SE.decodeHorizontallyIfPossible . fmap typeToDoc)

attachComment :: C -> D.Doc -> D.Doc
attachComment c doc =
  D.join [C.decodeHoisted c, doc]

attachLeadingComment :: C -> D.Doc -> D.Doc
attachLeadingComment c doc =
  D.join [C.decode c, doc]

attachBodyComment :: C -> D.Doc -> D.Doc
attachBodyComment c doc =
  D.join [C.decodeBreaking c, doc]

decodeBrace :: Bool -> C -> RawTerm -> C -> D.Doc
decodeBrace forceVertical c1 e c2 = do
  decodeBrace' forceVertical c1 (toDoc e) c2

decodeBrace' :: Bool -> C -> D.Doc -> C -> D.Doc
decodeBrace' forceVertical c1 d c2 = do
  let layout = if forceVertical then PI.nest else PI.idOrNest
  PI.arrange
    [ PI.inject $ D.text "{",
      layout $ D.join [attachBodyComment c1 d, C.decodeBreaking c2],
      PI.inject $ D.text "}"
    ]

decodeMagicArgs :: Maybe C -> [EL D.Doc] -> D.Doc
decodeMagicArgs mc args =
  SE.decode $ attachOptionalComment mc $ SE.fromListWithComment (Just SE.Paren) SE.Comma args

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
