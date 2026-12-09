module Kernel.Parse.Internal.RawTerm
  ( Handle (..),
    new,
    rawExpr,
    rawType,
    SourceAdmission (..),
    preBinder,
    ArrowMode (..),
    interpretName,
    symbolWithLocatorSuffix,
    parseDef,
    parseTropeEntryDef,
    parseAliasDef,
    parseNominalGeist,
    parseResourceGeist,
    declaredAttrs,
    parseConstantDef,
    binderOrType,
    parseImplicitParams,
    keyword,
    baseName,
    ensureDistinctBinderNames,
  )
where

import App.App (App)
import App.Run (raiseError)
import CodeParser.GetInfo
import CodeParser.Parser
import Control.Comonad.Cofree
import Control.Monad
import Control.Monad.Error.Class (throwError)
import Control.Monad.Trans
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Set qualified as S
import Data.Text qualified as T
import Gensym.Handle qualified as Gensym
import Language.Common.AttrSpec qualified as AS
import Language.Common.BaseName qualified as BN
import Language.Common.CallSite (IsDestinationCall, IsSourceArg)
import Language.Common.CodeVariant qualified as CV
import Language.Common.Const (doubleColon, nsSepChar)
import Language.Common.CreateSymbol (newAnonymousText)
import Language.Common.ExternalName qualified as EN
import Language.Common.Key
import Language.Common.LocalDefKind qualified as LDK
import Language.Common.NumericLiteral (isNumericLike)
import Language.Common.Rune qualified as RU
import Language.Common.VarKind qualified as VK
import Language.RawTerm.CreateHole qualified as RT
import Language.RawTerm.LetKind (LetKind)
import Language.RawTerm.LetKind qualified as LetKind
import Language.RawTerm.Name (Name (..))
import Language.RawTerm.Name qualified as N
import Language.RawTerm.NecessityVariant qualified as NV
import Language.RawTerm.RawBinder
import Language.RawTerm.RawIdent
import Language.RawTerm.RawPattern qualified as RP
import Language.RawTerm.RawTerm qualified as RT
import Logger.Hint
import SyntaxTree.Block
import SyntaxTree.C
import SyntaxTree.ParseSeries
import SyntaxTree.Series qualified as SE
import Text.Megaparsec
import Text.Megaparsec.Char (char)

newtype Handle = Handle
  { gensymHandle :: Gensym.Handle
  }

new :: Gensym.Handle -> Handle
new gensymHandle = do
  Handle {..}

rawExpr :: Handle -> Parser (RT.RawTerm, C)
rawExpr h = do
  m <- getCurrentHint
  (headSymbol, c) <- symbol'
  case LetKind.fromText headSymbol of
    Just kind ->
      rawTermLet h m kind c
    Nothing -> do
      case LDK.fromText headSymbol of
        Just kind ->
          rawTermLetRec h kind m c
        Nothing ->
          case NV.fromText headSymbol of
            Just variant ->
              rawTermBoxElim h m variant c
            Nothing ->
              case headSymbol of
                "invoke" ->
                  rawTermInvoke h m c
                "unpack-type" ->
                  rawTermTauElim h m c
                "pin" ->
                  rawTermPin h m c
                _ -> do
                  e1 <- rawTerm' Full h m headSymbol c
                  choice
                    [ do
                        c1 <- delimiter ";"
                        mExpr <- optional $ rawExpr h
                        case mExpr of
                          Just (e2, c2) ->
                            return (m :< RT.Seq e1 c1 e2, c2)
                          Nothing ->
                            return (m :< RT.SeqEnd (fst e1), snd e1 ++ c1),
                      return e1
                    ]

data TermMode
  = Full
  | Partial

rawTerm :: Handle -> Parser (RT.RawTerm, C)
rawTerm h = do
  m <- getCurrentHint
  (headSymbol, c) <- symbol'
  rawTerm' Full h m headSymbol c

rawTermPartial :: Handle -> Parser (RT.RawTerm, C)
rawTermPartial h = do
  m <- getCurrentHint
  (headSymbol, c) <- symbol'
  rawTerm' Partial h m headSymbol c

rawType :: Handle -> Parser (RT.RawType, C)
rawType h = do
  m <- getCurrentHint
  (headSymbol, c) <- symbol'
  rawType' h m headSymbol c

rawType' :: Handle -> Hint -> T.Text -> C -> Parser (RT.RawType, C)
rawType' h m headSymbol c =
  case headSymbol of
    "type" ->
      rawTypeTau m c
    "rune" ->
      rawTypeRune m c
    "pointer" ->
      rawTypePointer m c
    "void" ->
      rawTypeVoid m c
    "introspect" ->
      rawTypeIntrospect h m c
    "_" ->
      rawTypeHole h m c
    _
      | Just attr <- VK.fromDeclarableText headSymbol -> do
          (attrs, c') <- declaredAttrsAfter attr c
          choice
            [ rawTypeCode h m attrs c',
              rawTypePi h m attrs c'
            ]
    _ -> do
      (nameText, c') <- extendLocatorSuffix headSymbol c
      if T.null nameText
        then do
          choice
            [ rawTypeBrace h,
              rawTypePi h m S.empty [],
              rawTypeBox h,
              rawTypeBoxNoema h,
              rawTypeEmbed h,
              rawTypeCode h m S.empty [],
              rawTypeOption h
            ]
        else do
          name <- interpretNameText m nameText
          rawTypeTyAppCont h (m :< RT.TyVar name, c')

rawTerm' :: TermMode -> Handle -> Hint -> T.Text -> C -> Parser (RT.RawTerm, C)
rawTerm' mode h m headSymbol c = do
  case headSymbol of
    "function" -> do
      rawTermFunction h m c
    "introspect" -> do
      rawTermIntrospect h m c
    "static" -> do
      rawTermStatic m c
    "magic" -> do
      rawTermMagic h m c
    "match" -> do
      rawTermMatch h m c False
    "case" -> do
      rawTermMatch h m c True
    "box" -> do
      rawTermBoxIntro h m c
    "lift" -> do
      rawTermBoxIntroLift h m c
    "embed" -> do
      rawTermEmbedIntro h m c
    "quote" -> do
      rawTermCodeIntro h CV.CodeVariantK m c
    "promote" ->
      rawTermCodeIntro h CV.CodeVariantC m c
    "unquote" -> do
      rawTermCodeElim h m c
    "pack-type" -> do
      rawTermTauIntro h m c
    "exact" -> do
      rawTermPiElimExact h m c
    "if" -> do
      rawTermIf h m c
    "when" -> do
      rawTermWhen h m c
    "with" -> do
      rawTermWith h m c
    "admit" -> do
      rawTermAdmit m c
    "inferred" -> do
      spec <- liftIO $ AS.createHole (gensymHandle h)
      rawTermLambda h m spec c
    _
      | Just attr <- VK.fromDeclarableText headSymbol -> do
          (attrs, c') <- declaredAttrsAfter attr c
          rawTermLambda h m (AS.Declared attrs) c'
    _ -> do
      rawTermBase mode h m headSymbol c

rawTermInvoke :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermInvoke h m c1 = do
  tropes <- bareSeries SE.Comma $ do
    mTrope <- getCurrentHint
    (nameText, cName) <- symbolWithLocatorSuffix
    name <- interpretName mTrope nameText
    return ((mTrope, name), cName)
  c2 <- delimiter ";"
  (body, c) <- rawExpr h
  return (m :< RT.Invoke c1 tropes c2 body, c)

rawTermBase :: TermMode -> Handle -> Hint -> T.Text -> C -> Parser (RT.RawTerm, C)
rawTermBase mode h m headSymbol c = do
  (nameText, nameC, hasMetaDelimiter) <- extendTermLocatorSuffix headSymbol c
  if T.null nameText
    then do
      let parsers =
            [ rawTermLambda h m AS.empty [],
              rawTermTextIntro,
              rawTermRuneIntro,
              rawTermEmbody h
            ]
      case mode of
        Partial ->
          choice parsers
        Full ->
          choice $ rawTermBrace h : parsers
    else do
      name <- interpretName m nameText
      if hasMetaDelimiter
        then do
          (mImpArgs, cImpArgs) <- parseImplicitArgsMaybe h
          choice
            [ do
                (es, cArgs) <- seriesParen $ rawTerm h
                mDefaultArgs <- optional $ seriesBracket $ rawTermKeyValuePair h
                let piElimMeta = RT.PiElimMeta name nameC mImpArgs cImpArgs es
                case mDefaultArgs of
                  Nothing ->
                    return (m :< piElimMeta [] Nothing, cArgs)
                  Just (defaultArgs, cDefaultArgs) ->
                    return (m :< piElimMeta cArgs (Just defaultArgs), cDefaultArgs),
              do
                (es, cArgs) <- seriesBracket $ rawTerm h
                case mImpArgs of
                  Nothing ->
                    return (m :< RT.PiElimRule name nameC es, cArgs)
                  Just _ ->
                    lift $ raiseError m "Rule application cannot take implicit arguments",
              do
                (kvs, cArgs) <- keyValueArgs $ rawTermKeyValuePair h
                return (m :< RT.PiElimMetaByKey name nameC mImpArgs cImpArgs kvs, cArgs)
            ]
        else do
          prefix <- argPrefix h
          let parseByKey = do
                (fieldsWithRest, cArgs) <- keyValueArgs $ rawTermMarkedKeyValuePair h
                (fields, restArg) <- lift $ extractRestArg fieldsWithRest
                let ArgPrefix {hasDestinationMark, impArgs, prefixComment} = prefix
                let byKeyTerm = RT.PiElimByKey name nameC impArgs hasDestinationMark prefixComment fields restArg
                return (m :< byKeyTerm, cArgs)
          let parseCont =
                rawTermPiElimCont h m name nameC prefix
          case mode of
            Full ->
              choice [parseByKey, parseCont]
            Partial ->
              parseCont

data ArgPrefix = ArgPrefix
  { hasDestinationMark :: Bool,
    impArgs :: Maybe (SE.Series RT.RawType),
    prefixComment :: C
  }

argPrefix :: Handle -> Parser ArgPrefix
argPrefix h = do
  mDest <- optional $ delimiter "@"
  (mImpArgs, cImpArgs) <- parseImplicitArgsMaybe h
  return $ ArgPrefix {hasDestinationMark = isJust mDest, impArgs = mImpArgs, prefixComment = fromMaybe [] mDest ++ cImpArgs}

optionalArgList :: Handle -> Hint -> ArgPrefix -> Parser (Maybe PiElimArgList)
optionalArgList h m prefix = do
  mArgs <- optional $ rawTermPiElimArgs h prefix
  case mArgs of
    Just _ ->
      return mArgs
    Nothing -> do
      when (hasDestinationMark prefix) $
        lift $
          raiseError m "`@` must introduce the argument list of a call"
      return Nothing

rawTermPiElimCont :: Handle -> Hint -> Name -> C -> ArgPrefix -> Parser (RT.RawTerm, C)
rawTermPiElimCont h m name c prefix = do
  let e = m :< RT.Var name
  mFirstArgs <- optionalArgList h m prefix
  case mFirstArgs of
    Just firstArgs -> do
      rest <- rawTermPiElimArgsCont h m
      return $ foldPiElim m (e, c) (firstArgs : rest)
    Nothing ->
      case impArgs prefix of
        Just impArgs' ->
          return (m :< RT.PiElimImplicit name c impArgs', prefixComment prefix)
        Nothing ->
          return (e, c)

rawTermPiElimArgsCont :: Handle -> Hint -> Parser [PiElimArgList]
rawTermPiElimArgsCont h m = do
  prefix <- argPrefix h
  mArgs <- optionalArgList h m prefix
  case mArgs of
    Just args ->
      (args :) <$> rawTermPiElimArgsCont h m
    Nothing -> do
      when (isJust (impArgs prefix)) $
        lift $
          raiseError m "Implicit arguments must introduce the argument list of a call"
      return []

type PiElimDefaultArgs =
  SE.Series (Hint, Key, C, C, RT.RawTerm)

type PiElimArgs =
  ( Maybe (SE.Series RT.RawType),
    C,
    IsDestinationCall,
    SE.Series (RT.MarkedArg RT.RawTerm),
    C,
    Maybe PiElimDefaultArgs
  )

rawTermMarkedArg :: Handle -> Parser (RT.MarkedArg RT.RawTerm, C)
rawTermMarkedArg h = do
  (isSourceArg, cSource) <- sourceArgMark
  (e, c) <- rawTerm h
  return ((e, isSourceArg), cSource ++ c)

type PiElimArgList =
  (PiElimArgs, C)

rawTermPiElimArgs ::
  Handle ->
  ArgPrefix ->
  Parser PiElimArgList
rawTermPiElimArgs h (ArgPrefix {hasDestinationMark, impArgs, prefixComment}) = do
  (expArgs, c2) <- seriesParen (rawTermMarkedArg h)
  mDefaultArgs <- optional $ seriesBracket $ rawTermKeyValuePair h
  case mDefaultArgs of
    Nothing ->
      return ((impArgs, prefixComment, hasDestinationMark, expArgs, [], Nothing), c2)
    Just (defaultArgs, c3) ->
      return ((impArgs, prefixComment, hasDestinationMark, expArgs, c2, Just defaultArgs), c3)

rawTypeTyAppCont :: Handle -> (RT.RawType, C) -> Parser (RT.RawType, C)
rawTypeTyAppCont h (t@(m :< _), c) = do
  argListList <- many $ seriesParen (rawType h)
  return $ foldTyApp m (t, c) argListList

rawTypePi :: Handle -> Hint -> S.Set VK.TypeAttr -> C -> Parser (RT.RawType, C)
rawTypePi h m typeAttrs cAttrs = do
  impParams <- parseImplicitParams h
  expParams <- seriesParen $ binderOrType h SourceAdmissible
  (valuelessDefaultParams, cDefault) <- parseValuelessDefaultParams h
  let defaultParams = (fmap fst valuelessDefaultParams, cDefault)
  lift $ ensureDistinctBinderNames $ SE.extract (fst impParams) ++ SE.extract (fst expParams) ++ SE.extract (fst defaultParams)
  (isDestinationPassing, cArrow) <- parseCodArrow ArrowObject
  let piKind = if isDestinationPassing then RT.PiDestinationPassing else RT.PiNormal
  (cod, c) <- rawType h
  loc <- getCurrentLoc
  return (m :< RT.Pi (typeAttrs, cAttrs) impParams expParams defaultParams piKind cArrow cod loc, c)

rawTermLambda :: Handle -> Hint -> AS.AttrSpec -> C -> Parser (RT.RawTerm, C)
rawTermLambda h m typeAttrs cAttrs = do
  impParams <- parseImplicitParams h
  expParams@(expSeries, _) <- seriesParen $ preBinder h SourceAdmissible
  defaultParams <- parseDefaultParams h
  lift $ ensureDistinctBinderNames $ SE.extract (fst impParams) ++ SE.extract expSeries ++ map fst (SE.extract (fst defaultParams))
  cod <- liftIO $ RT.createTypeHole (gensymHandle h) m
  (isDestinationPassing, cArrow) <- parseLambdaArrow
  (c2, ((e, c3), loc, c)) <- betweenBrace' $ rawExpr h
  let geist =
        RT.RawGeist
          { hint = m,
            name = ((), []),
            isConstLike = False,
            isDestinationPassing,
            typeAttrs,
            impParams,
            defaultParams,
            expParams,
            cod = ([], cod)
          }
  let defInfo =
        RT.RawDef
          { geist,
            leadingComment = cArrow ++ c2,
            body = e,
            trailingComment = c3,
            endLoc = loc
          }
  return (m :< RT.PiIntro cAttrs defInfo, c)

rawTermFunction :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermFunction h m c0 = do
  (defInfo, c) <- parseDef ArrowObject h functionName
  return (m :< RT.PiIntroFunction c0 defInfo, c)

attrSpec :: Handle -> Parser (AS.AttrSpec, C)
attrSpec h =
  choice
    [ do
        c <- keyword "inferred"
        spec <- liftIO $ AS.createHole (gensymHandle h)
        return (spec, c),
      do
        (attrs, c) <- declaredAttrs
        return (AS.Declared attrs, c)
    ]

functionName :: Parser (T.Text, C)
functionName = do
  (name, c) <- baseName
  return (BN.reify name, c)

rawTermKeyValuePair :: Handle -> Parser ((Hint, Key, C, C, RT.RawTerm), C)
rawTermKeyValuePair h = do
  m <- getCurrentHint
  (key, c1) <- symbol
  choice
    [ do
        c2 <- delimiter ":="
        (value, c) <- rawTerm h
        return ((m, key, c1, c2, value), c),
      do
        return ((m, key, [], [], m :< RT.Var (Bare key)), c1)
    ]

rawTermMarkedKeyValuePair :: Handle -> Parser (RT.KeyValueArg RT.RawTerm, C)
rawTermMarkedKeyValuePair h = do
  m <- getCurrentHint
  (isSourceArg, cSource) <- sourceArgMark
  (key, c1) <- symbol
  markedKeyValueCont h m key (cSource ++ c1) isSourceArg

markedKeyValueCont :: Handle -> Hint -> Key -> C -> IsSourceArg -> Parser (RT.KeyValueArg RT.RawTerm, C)
markedKeyValueCont h m key c1 isSourceArg = do
  mPrevValue <- optional $ prevValueBinder h
  let base =
        RT.KeyValueArg
          { RT.kvHint = m,
            RT.kvKey = key,
            RT.kvKeyComment = c1,
            RT.kvValueComment = [],
            RT.kvPrevValue = mPrevValue,
            RT.kvValue = (m :< RT.Var (Bare key), isSourceArg)
          }
  let parseValue = do
        c2 <- delimiter ":="
        (value, c) <- rawTerm h
        return (base {RT.kvValueComment = c2, RT.kvValue = (value, isSourceArg)}, c)
  case mPrevValue of
    Just _ ->
      parseValue
    Nothing ->
      choice [parseValue, return (base {RT.kvKeyComment = []}, c1)]

prevValueBinder :: Handle -> Parser RT.PrevValue
prevValueBinder h = do
  cAs <- keyword "as"
  ((mx, k, x), cx) <- binderName h
  return $
    RT.PrevValue
      { RT.prevValueHint = mx,
        RT.prevValueKind = k,
        RT.prevValueName = x,
        RT.prevValueKeywordComment = cAs,
        RT.prevValueComment = cx
      }

extractRestArg ::
  SE.Series (RT.KeyValueArg RT.RawTerm) ->
  App (SE.Series (RT.KeyValueArg RT.RawTerm), Maybe (Hint, C, C, RT.RawTerm))
extractRestArg fieldSeries = do
  result@(fields, restArg) <- extractRestArg' fieldSeries (SE.elems fieldSeries) [] Nothing
  when (isNothing restArg) $
    forM_ (SE.extract fields) $ \field ->
      forM_ (RT.kvPrevValue field) $ \prevValue ->
        raiseError (RT.prevValueHint prevValue) $
          "`as` names the previous value of a field, so it can only be used in a record update"
  return result

extractRestArg' ::
  SE.Series (RT.KeyValueArg RT.RawTerm) ->
  [(C, RT.KeyValueArg RT.RawTerm)] ->
  [(C, RT.KeyValueArg RT.RawTerm)] ->
  Maybe (Hint, C, C, RT.RawTerm) ->
  App (SE.Series (RT.KeyValueArg RT.RawTerm), Maybe (Hint, C, C, RT.RawTerm))
extractRestArg' fieldSeries elems acc restArg = do
  case elems of
    [] ->
      return (fieldSeries {SE.elems = reverse acc}, restArg)
    (c, field) : rest
      | RT.kvKey field == ".." -> do
          let m = RT.kvHint field
          let restComment = RT.kvKeyComment field ++ RT.kvValueComment field
          when (snd (RT.kvValue field)) $
            raiseError m "The pseudo-field `..` names no parameter, so it cannot be marked with `~`"
          forM_ (RT.kvPrevValue field) $ \prevValue ->
            raiseError (RT.prevValueHint prevValue) $
              "The pseudo-field `..` names no field, so it cannot be given a previous value"
          case restArg of
            Just (_, _, _, _) ->
              raiseError m "The pseudo-field `..` can be specified at most once"
            Nothing ->
              extractRestArg' fieldSeries rest acc $ Just (m, c, restComment, fst (RT.kvValue field))
    entry : rest ->
      extractRestArg' fieldSeries rest (entry : acc) restArg

rawTermLet :: Handle -> Hint -> LetKind -> C -> Parser (RT.RawTerm, C)
rawTermLet h mLet letKind c1 = do
  ((mx, patInner), c2) <- rawTermPattern h
  (c3, (t, c4)) <- rawTermLetVarAscription h mx
  noeticVarList <- parseOnClause h
  c5 <- delimiter "="
  (e1, c6) <- rawTerm h
  loc <- getCurrentLoc
  c7 <- delimiter ";"
  (e2, c) <- rawExpr h
  endLoc <- getCurrentLoc
  let mxt = (mx, patInner, c2, c3, t)
  if SE.isEmpty noeticVarList
    then return (mLet :< RT.Let letKind c1 mxt c4 c5 e1 c6 loc c7 e2 endLoc, c)
    else return (mLet :< RT.LetOn letKind c1 mxt c4 noeticVarList c5 e1 c6 loc c7 e2 endLoc, c)

parseOnClause :: Handle -> Parser (SE.Series (Hint, VK.VarKind, RawIdent))
parseOnClause h = do
  noeticVarList <-
    choice
      [ do
          c <- keyword "on"
          vs <- bareSeries SE.Comma $ binderName h
          return $ SE.pushComment c vs,
        return $ SE.emptySeries' Nothing SE.Comma
      ]
  lift $ ensureIdentLinearity S.empty $ SE.extract noeticVarList
  return noeticVarList

rawTermLetRec :: Handle -> LDK.LocalDefKind -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermLetRec h kind m c0 = do
  let arrowMode = if LDK.isMeta kind then ArrowMeta else ArrowObject
  (defInfo, c1) <- parseDef arrowMode h $ do
    (name, c) <- baseName
    name' <- liftIO $ adjustAnonymousVar h name
    return (name', c)
  loc <- getCurrentLoc
  c2 <- delimiter ";"
  (cont, c) <- rawExpr h
  endLoc <- getCurrentLoc
  return (m :< RT.LetRec kind c0 defInfo c1 loc c2 cont endLoc, c)

rawTermBoxElim :: Handle -> Hint -> NV.NecessityVariant -> C -> Parser (RT.RawTerm, C)
rawTermBoxElim h mLet nv c1 = do
  ((mx, patInner), c2) <- rawTermPattern h
  (c3, (t, c4)) <- rawTermLetVarAscription h mx
  noeticVarList <- parseOnClause h
  c5 <- delimiter "="
  (e1, c6) <- rawTerm h
  loc <- getCurrentLoc
  c7 <- delimiter ";"
  (e2, c) <- rawExpr h
  endLoc <- getCurrentLoc
  return (mLet :< RT.BoxElim nv False c1 (mx, patInner, c2, c3, t) c4 noeticVarList c5 e1 c6 loc c7 e2 endLoc, c)

rawTermPin :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermPin h m c1 = do
  ((mx, k, x), c2) <- binderName h
  (c3, (t, c4)) <- rawTermLetVarAscription h mx
  noeticVarList <- parseOnClause h
  c5 <- delimiter "="
  (e1, c6) <- rawTerm h
  loc <- getCurrentLoc
  c7 <- delimiter ";"
  (e2, c) <- rawExpr h
  endLoc <- getCurrentLoc
  return (m :< RT.Pin c1 (mx, k, x, c2, c3, t) c4 noeticVarList c5 e1 c6 loc c7 e2 endLoc, c)

rawTermTauElim :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermTauElim h m c1 = do
  (attrs, cAttr) <- unsafeTypeAttrMarks
  ((mx, x), c2) <- var h
  let k = foldr VK.withAttr VK.normal attrs
  c3 <- delimiter "="
  (e1, c4) <- rawTerm h
  loc <- getCurrentLoc
  c5 <- delimiter ";"
  (e2, c) <- rawExpr h
  endLoc <- getCurrentLoc
  return (m :< RT.TauElim (c1 ++ cAttr) (mx, k, x, c2) c3 e1 c4 loc c5 e2 endLoc, c)

rawTermLetVarAscription :: Handle -> Hint -> Parser (C, (RT.RawType, C))
rawTermLetVarAscription h m = do
  (c, mtc) <- rawTermLetVarAscription' h
  case mtc of
    Just tc ->
      return (c, tc)
    Nothing -> do
      t <- liftIO $ RT.createTypeHole (gensymHandle h) m
      return (c, (t, []))

rawTermLetVarAscription' :: Handle -> Parser (C, Maybe (RT.RawType, C))
rawTermLetVarAscription' h =
  choice
    [ do
        c <- delimiter ":"
        tc <- rawType h
        return (c, Just tc),
      return ([], Nothing)
    ]

ensureIdentLinearity :: S.Set RawIdent -> [(Hint, VK.VarKind, RawIdent)] -> App ()
ensureIdentLinearity foundVarSet vs =
  case vs of
    [] ->
      return ()
    (m, _, name) : rest
      | S.member name foundVarSet ->
          raiseError m $ "Found a non-linear occurrence of `" <> name <> "`."
      | otherwise ->
          ensureIdentLinearity (S.insert name foundVarSet) rest

rawTermEmbody :: Handle -> Parser (RT.RawTerm, C)
rawTermEmbody h = do
  m <- getCurrentHint
  c1 <- delimiter "*"
  (e, c) <- rawTermPartial h
  return (m :< RT.Embody e, c1 ++ c)

rawTypeTau :: Hint -> C -> Parser (RT.RawType, C)
rawTypeTau m c = do
  return (m :< RT.Tau, c)

rawTypePointer :: Hint -> C -> Parser (RT.RawType, C)
rawTypePointer m c = do
  return (m :< RT.Pointer, c)

rawTypeVoid :: Hint -> C -> Parser (RT.RawType, C)
rawTypeVoid m c = do
  return (m :< RT.Void, c)

rawTypeHole :: Handle -> Hint -> C -> Parser (RT.RawType, C)
rawTypeHole h m c = do
  hole <- liftIO $ RT.createTypeHole (gensymHandle h) m
  return (hole, c)

rawTypeIntrospect :: Handle -> Hint -> C -> Parser (RT.RawType, C)
rawTypeIntrospect h m c1 = do
  (key, c2) <- symbol
  (clauseList, c) <- seriesBraceList $ rawTypeIntrospectiveClause h
  return (m :< RT.TyIntrospect c1 key c2 clauseList, c)

rawTypeIntrospectiveClause :: Handle -> Parser ((RT.IntrospectClauseKey, C, RT.RawType), C)
rawTypeIntrospectiveClause h = do
  mKey <- getCurrentHint
  (s, cKey) <- symbol
  cArrow <- delimiter "=>"
  (body, c) <- rawType h
  if s /= "default"
    then return (((mKey, Just s), cKey ++ cArrow, body), c)
    else return (((mKey, Nothing), cKey ++ cArrow, body), c)

parseDef :: ArrowMode -> Handle -> Parser (a, C) -> Parser (RT.RawDef a, C)
parseDef arrowMode h =
  parseDefWith arrowMode (parseImplicitParams h) (parseDefaultParams h) h

parseTropeEntryDef :: ArrowMode -> Handle -> Parser (a, C) -> Parser (RT.RawTropeEntryDef a, C)
parseTropeEntryDef arrowMode h =
  parseDefWith arrowMode (return RT.emptyImpParams) (parseValuelessDefaultParams h) h

parseDefWith ::
  ArrowMode ->
  Parser (SE.Series (RawBinder RT.RawType), C) ->
  Parser (SE.Series (RawBinder RT.RawType, v), C) ->
  Handle ->
  Parser (a, C) ->
  Parser (RT.RawDefF v a, C)
parseDefWith arrowMode impParamsParser defaultParamsParser h nameParser = do
  (geist, c1) <- parseGeistWith arrowMode impParamsParser defaultParamsParser h nameParser
  (c2, ((e, c3), loc, c)) <- betweenBrace' $ rawExpr h
  return
    ( RT.RawDef
        { geist,
          leadingComment = c1 ++ c2,
          body = e,
          trailingComment = c3,
          endLoc = loc
        },
      c
    )

parseAliasDef :: Handle -> Parser (a, C) -> Parser (RT.RawTypeDef a, C)
parseAliasDef h nameParser = do
  (geist, c1) <- parseAliasGeist h nameParser
  (c2, ((t, c3), loc, c)) <- betweenBrace' $ rawType h
  return
    ( RT.RawTypeDef
        { typeGeist = geist,
          typeLeadingComment = c1 ++ c2,
          typeBody = t,
          typeTrailingComment = c3,
          typeEndLoc = loc
        },
      c
    )

data ArrowMode
  = ArrowMeta
  | ArrowObject

parseNominalGeist :: ArrowMode -> Handle -> Parser (a, C) -> Parser (RT.RawNominalGeist a, C)
parseNominalGeist arrowMode h =
  parseGeistWith arrowMode (parseImplicitParams h) (parseValuelessDefaultParams h) h

parseGeistWith ::
  ArrowMode ->
  Parser (SE.Series (RawBinder RT.RawType), C) ->
  Parser (SE.Series (RawBinder RT.RawType, v), C) ->
  Handle ->
  Parser (a, C) ->
  Parser (RT.RawGeistF v a, C)
parseGeistWith arrowMode impParamsParser defaultParamsParser h nameParser = do
  (typeAttrs, cAttrs) <- attrSpec h
  m <- getCurrentHint
  (name, cName) <- nameParser
  impParams <- impParamsParser
  let isConstLike = False
  expParams@(expSeries, _) <- seriesParen $ mandatoryBinder h SourceAdmissible
  defaultParams <- defaultParamsParser
  lift $ ensureDistinctBinderNames $ SE.extract (fst impParams) ++ SE.extract expSeries ++ map fst (SE.extract (fst defaultParams))
  (isDestinationPassing, c2, (cod, c)) <- parseDefInfoCod arrowMode h
  let geist =
        RT.RawGeist
          { hint = m,
            name = (name, cAttrs ++ cName),
            isConstLike,
            isDestinationPassing,
            typeAttrs,
            impParams,
            defaultParams,
            expParams,
            cod = (c2, cod)
          }
  return (geist, c)

parseAliasGeist :: Handle -> Parser (a, C) -> Parser (RT.RawGeistF v a, C)
parseAliasGeist h nameParser = do
  m <- getCurrentHint
  (name', c1) <- nameParser
  impParams <- parseImplicitParams h
  (isConstLike, expParams@(expSeries, _)) <- do
    choice
      [ do
          expDomParamList <- seriesParen $ preBinder h SourceInadmissible
          return (False, expDomParamList),
        return (True, (SE.emptySeries (Just SE.Paren) SE.Comma, []))
      ]
  lift $ ensureDistinctBinderNames $ SE.extract (fst impParams) ++ SE.extract expSeries
  mCod <- getCurrentHint
  let cod = mCod :< RT.Tau
  let isDestinationPassing = False
  return
    ( RT.RawGeist
        { hint = m,
          name = (name', c1),
          isConstLike,
          isDestinationPassing,
          typeAttrs = AS.empty,
          impParams,
          defaultParams = RT.emptyDefaultParams,
          expParams,
          cod = ([], cod)
        },
      []
    )

parseResourceGeist :: Parser (a, C) -> Parser (RT.RawGeistF v a, C)
parseResourceGeist nameParser = do
  m <- getCurrentHint
  (name', c1) <- nameParser
  let isConstLike = True
  let isDestinationPassing = False
  let cod = m :< RT.Tau
  return
    ( RT.RawGeist
        { hint = m,
          name = (name', c1),
          isConstLike,
          isDestinationPassing,
          typeAttrs = AS.empty,
          impParams = RT.emptyImpParams,
          defaultParams = RT.emptyDefaultParams,
          expParams = RT.emptyParams,
          cod = ([], cod)
        },
      []
    )

parseConstantDef :: Handle -> Parser (a, C) -> Parser (RT.RawDef a, C)
parseConstantDef h nameParser = do
  (geist, c1) <- parseConstantGeist h nameParser
  (c2, ((e, c3), loc, c)) <- betweenBrace' $ rawExpr h
  return
    ( RT.RawDef
        { geist,
          leadingComment = c1 ++ c2,
          body = e,
          trailingComment = c3,
          endLoc = loc
        },
      c
    )

parseConstantGeist :: Handle -> Parser (a, C) -> Parser (RT.RawGeistF v a, C)
parseConstantGeist h nameParser = do
  m <- getCurrentHint
  (name', c1) <- nameParser
  impParams <- parseImplicitParams h
  lift $ ensureDistinctBinderNames $ SE.extract (fst impParams)
  let isConstLike = True
  c2 <- delimiter ":"
  (cod, c) <- rawType h
  let isDestinationPassing = False
  return
    ( RT.RawGeist
        { hint = m,
          name = (name', c1),
          isConstLike,
          isDestinationPassing,
          typeAttrs = AS.empty,
          impParams,
          defaultParams = RT.emptyDefaultParams,
          expParams = RT.emptyParams,
          cod = (c2, cod)
        },
      c
    )

parseImplicitParams :: Handle -> Parser (SE.Series (RawBinder RT.RawType), C)
parseImplicitParams h =
  choice
    [ do
        (s, c) <- seriesAngle $ parseImplicitParam h
        return (s, c),
      return RT.emptyImpParams
    ]

parseDefaultParams :: Handle -> Parser (SE.Series (RawBinder RT.RawType, RT.RawTerm), C)
parseDefaultParams h =
  choice
    [ do
        (s, c) <- seriesBracket $ preBinderWithDefault h
        return (s, c),
      return RT.emptyDefaultParams
    ]

parseValuelessDefaultParams :: Handle -> Parser (SE.Series (RawBinder RT.RawType, ()), C)
parseValuelessDefaultParams h =
  choice
    [ do
        (s, c) <- seriesBracket $ preBinder h SourceInadmissible
        return (fmap (,()) s, c),
      return RT.emptyDefaultParams
    ]

parseImplicitArgsMaybe :: Handle -> Parser (Maybe (SE.Series RT.RawType), C)
parseImplicitArgsMaybe h =
  choice
    [ do
        (s, c) <- seriesAngle $ rawType h
        return (Just s, c),
      return (Nothing, [])
    ]

parseImplicitParam :: Handle -> Parser (RawBinder RT.RawType, C)
parseImplicitParam h = do
  (attrs, cAttr) <- typeAttrMarks
  ((m, k, x), varC) <- binderName h
  let k' = foldr VK.withAttr k attrs
  let c = cAttr ++ varC
  choice
    [ do
        c1 <- ascription
        (a, c2) <- rawType h
        return ((m, k', x, c, c1, a), c2),
      do
        hole <- liftIO $ RT.createTypeHole (gensymHandle h) m
        return ((m, k', x, [], [], hole), c)
    ]

typeAttrMarks :: Parser ([VK.TypeAttr], C)
typeAttrMarks =
  attrMarks VK.reifyAttr [minBound .. maxBound]

declaredAttrs :: Parser (S.Set VK.TypeAttr, C)
declaredAttrs = do
  (attrs, c) <- attrMarks VK.reifyAttr VK.declarableAttrs
  return (S.fromList attrs, c)

declaredAttrsAfter :: VK.TypeAttr -> C -> Parser (S.Set VK.TypeAttr, C)
declaredAttrsAfter attr c = do
  (attrs, cAttrs) <- declaredAttrs
  return (S.insert attr attrs, c ++ cAttrs)

unsafeTypeAttrMarks :: Parser ([VK.TypeAttr], C)
unsafeTypeAttrMarks =
  attrMarks VK.reifyUnsafeAttr [minBound .. maxBound]

attrMarks :: (VK.TypeAttr -> T.Text) -> [VK.TypeAttr] -> Parser ([VK.TypeAttr], C)
attrMarks reify candidates = do
  results <- many $ choice $ flip map candidates $ \attr -> do
    c <- keyword (reify attr)
    return (attr, c)
  let (attrs, cs) = unzip results
  return (attrs, concat cs)

ensureDistinctBinderNames :: [RawBinder a] -> App ()
ensureDistinctBinderNames binders =
  ensureDistinctNames S.empty $ map (\(m, _, x, _, _, _) -> (m, x)) binders

ensureDistinctNames :: S.Set RawIdent -> [(Hint, RawIdent)] -> App ()
ensureDistinctNames foundVarSet vs =
  case vs of
    [] ->
      return ()
    (m, name) : rest
      | S.member name foundVarSet ->
          raiseError m $ "Found a non-linear occurrence of `" <> name <> "`."
      | otherwise ->
          ensureDistinctNames (S.insert name foundVarSet) rest

parseDefInfoCod :: ArrowMode -> Handle -> Parser (Bool, C, (RT.RawType, C))
parseDefInfoCod arrowMode h = do
  (isDestinationPassing, c) <- parseCodArrow arrowMode
  t <- rawType h
  return (isDestinationPassing, c, t)

parseCodArrow :: ArrowMode -> Parser (Bool, C)
parseCodArrow arrowMode =
  case arrowMode of
    ArrowMeta -> do
      c <- delimiter "->"
      return (False, c)
    ArrowObject ->
      choice
        [ do
            c <- delimiter "->>"
            return (True, c),
          do
            c <- delimiter "->"
            return (False, c)
        ]

parseLambdaArrow :: Parser (Bool, C)
parseLambdaArrow =
  choice
    [ do
        c <- delimiter "=>>"
        return (True, c),
      do
        c <- delimiter "=>"
        return (False, c)
    ]

adjustAnonymousVar :: Handle -> BN.BaseName -> IO T.Text
adjustAnonymousVar h bn = do
  let bn' = BN.reify bn
  if bn' /= "_"
    then return bn'
    else newAnonymousText (gensymHandle h)

rawTermMagic :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermMagic h m c = do
  choice
    [ rawTermMagicCast h m c,
      rawTermMagicStore h m c,
      rawTermMagicLoad h m c,
      rawTermMagicShift h m c,
      rawTermMagicAlloca h m c,
      rawTermMagicCalloc h m c,
      rawTermMagicMallocOpaque h m c,
      rawTermMagicMalloc h m c,
      rawTermMagicRealloc h m c,
      rawTermMagicFree h m c,
      rawTermMagicExternal h m c,
      rawTermMagicOpaqueValue h m c,
      rawTermMagicCallType h m c,
      rawTermMagicInspectType h m c,
      rawTermMagicEqType h m c,
      rawTermMagicShowType h m c,
      rawTermMagicTextCons h m c,
      rawTermMagicTextUncons h m c,
      rawTermMagicMakeSwitch h m c,
      rawTermMagicFreeVariables h m c,
      rawTermMagicCompileError h m c,
      rawTermMagicGetOriginFileName h m c,
      rawTermMagicGetOriginLine h m c,
      rawTermMagicGetOriginColumn h m c
    ]

rawTermMagicBase :: T.Text -> Parser (C -> C -> a) -> Parser (a, C)
rawTermMagicBase k parser = do
  c1 <- keyword k
  (c2, (magicF, c3)) <- betweenParen parser
  return (magicF c1 c2, c3)

rawTermMagicCast :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermMagicCast h m c = do
  rawTermMagicBase "cast" $ do
    castFrom <- rawType h
    c3 <- delimiter ","
    castTo <- rawType h
    c4 <- delimiter ","
    value <- rawTerm h
    c6 <- optional $ delimiter ","
    return $ \c1 c2 -> m :< RT.Magic c (RT.Cast c1 (c2, castFrom) (c3, castTo) (c4, value) c6)

rawTermMagicStore :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermMagicStore h m c = do
  rawTermMagicBase "store" $ do
    t <- rawType h
    c3 <- delimiter ","
    value <- rawTerm h
    c4 <- delimiter ","
    pointer <- rawTerm h
    c5 <- optional $ delimiter ","
    return $ \c1 c2 -> m :< RT.Magic c (RT.Store c1 (c2, t) (c3, value) (c4, pointer) c5)

rawTermMagicLoad :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermMagicLoad h m c = do
  rawTermMagicBase "load" $ do
    t <- rawType h
    c3 <- delimiter ","
    pointer <- rawTerm h
    c4 <- optional $ delimiter ","
    return $ \c1 c2 -> m :< RT.Magic c (RT.Load c1 (c2, t) (c3, pointer) c4)

rawTermMagicShift :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermMagicShift h m c = do
  rawTermMagicBase "shift" $ do
    pointer <- rawTerm h
    c3 <- delimiter ","
    offset <- rawTerm h
    c4 <- optional $ delimiter ","
    return $ \c1 c2 -> m :< RT.Magic c (RT.Shift c1 (c2, pointer) (c3, offset) c4)

rawTermMagicAlloca :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermMagicAlloca h m c = do
  rawTermMagicBase "alloca" $ do
    t <- rawType h
    c3 <- delimiter ","
    size <- rawTerm h
    c4 <- optional $ delimiter ","
    return $ \c1 c2 -> m :< RT.Magic c (RT.Alloca c1 (c2, t) (c3, size) c4)

rawTermMagicCalloc :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermMagicCalloc h m c = do
  rawTermMagicBase "calloc" $ do
    num <- rawTerm h
    c3 <- delimiter ","
    size <- rawTerm h
    c4 <- optional $ delimiter ","
    return $ \c1 c2 -> m :< RT.Magic c (RT.Calloc c1 (c2, num) (c3, size) c4)

rawTermMagicMalloc :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermMagicMalloc h m c = do
  rawTermMagicBase "malloc" $ do
    size <- rawTerm h
    c3 <- optional $ delimiter ","
    return $ \c1 c2 -> m :< RT.Magic c (RT.Malloc c1 (c2, size) c3)

rawTermMagicMallocOpaque :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermMagicMallocOpaque h m c = do
  rawTermMagicBase "malloc-opaque" $ do
    size <- rawTerm h
    c3 <- optional $ delimiter ","
    return $ \c1 c2 -> m :< RT.Magic c (RT.MallocOpaque c1 (c2, size) c3)

rawTermMagicRealloc :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermMagicRealloc h m c = do
  rawTermMagicBase "realloc" $ do
    ptr <- rawTerm h
    c3 <- delimiter ","
    size <- rawTerm h
    c4 <- optional $ delimiter ","
    return $ \c1 c2 -> m :< RT.Magic c (RT.Realloc c1 (c2, ptr) (c3, size) c4)

rawTermMagicFree :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermMagicFree h m c = do
  rawTermMagicBase "free" $ do
    ptr <- rawTerm h
    c3 <- optional $ delimiter ","
    return $ \c1 c2 -> m :< RT.Magic c (RT.Free c1 (c2, ptr) c3)

rawTermMagicExternal :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermMagicExternal h m c0 = do
  c1 <- keyword "external"
  mUse <- getCurrentHint
  (extName, cExt) <- symbol
  let extName' = EN.ExternalName extName
  choice
    [ do
        (es, c2) <- seriesParen (rawTerm h)
        choice
          [ do
              (s, c) <- seriesParen (rawTermAndLowType h)
              return (m :< RT.Magic c0 (RT.External c1 mUse extName' cExt es (Just (c2, s))), c),
            return (m :< RT.Magic c0 (RT.External c1 mUse extName' cExt es Nothing), c2)
          ],
      return (m :< RT.Magic c0 (RT.Global c1 mUse extName'), cExt)
    ]

rawTermAndLowType :: Handle -> Parser (RT.VarArg, C)
rawTermAndLowType h = do
  m <- getCurrentHint
  (t, c1) <- rawType h
  (e, c) <- rawTerm h
  return ((m, t, c1, e), c)

rawTermMagicOpaqueValue :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermMagicOpaqueValue h m c0 = do
  c1 <- keyword "opaque-value"
  (c2, (e, c)) <- betweenBrace $ rawExpr h
  return (m :< RT.Magic c0 (RT.OpaqueValue c1 (c2, e)), c)

rawTermMagicCallType :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermMagicCallType h m c = do
  rawTermMagicBase "call-type" $ do
    func <- rawTerm h
    c3 <- delimiter ","
    arg1 <- rawTerm h
    c4 <- delimiter ","
    arg2 <- rawTerm h
    c5 <- delimiter ","
    arg3 <- rawTerm h
    c6 <- optional $ delimiter ","
    return $ \c1 c2 -> m :< RT.Magic c (RT.CallType c1 (c2, func) (c3, arg1) (c4, arg2) (c5, arg3) c6)

rawTermMagicInspectType :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermMagicInspectType h m c = do
  rawTermMagicBase "inspect-type" $ do
    typeExpr <- rawType h
    c3 <- optional $ delimiter ","
    return $ \c1 c2 -> m :< RT.Magic c (RT.InspectType c1 (c2, typeExpr) c3)

rawTermMagicEqType :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermMagicEqType h m c = do
  rawTermMagicBase "eq-type" $ do
    typeExpr1 <- rawType h
    c3 <- delimiter ","
    typeExpr2 <- rawType h
    c4 <- optional $ delimiter ","
    return $ \c1 c2 -> m :< RT.Magic c (RT.EqType c1 (c2, typeExpr1) (c3, typeExpr2) c4)

rawTermMagicShowType :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermMagicShowType h m c = do
  rawTermMagicBase "show-type" $ do
    typeExpr <- rawType h
    c3 <- optional $ delimiter ","
    return $ \c1 c2 -> m :< RT.Magic c (RT.ShowType c1 (c2, typeExpr) c3)

rawTermMagicTextCons :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermMagicTextCons h m c = do
  rawTermMagicBase "text-cons" $ do
    runeTerm <- rawTerm h
    c3 <- delimiter ","
    textTerm <- rawTerm h
    c4 <- optional $ delimiter ","
    return $ \c1 c2 -> m :< RT.Magic c (RT.TextCons c1 (c2, runeTerm) (c3, textTerm) c4)

rawTermMagicTextUncons :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermMagicTextUncons h m c = do
  rawTermMagicBase "text-uncons" $ do
    textTerm <- rawTerm h
    c3 <- optional $ delimiter ","
    return $ \c1 c2 -> m :< RT.Magic c (RT.TextUncons c1 (c2, textTerm) c3)

rawTermMagicMakeSwitch :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermMagicMakeSwitch h m c = do
  rawTermMagicBase "make-switch" $ do
    keyTerm <- rawTerm h
    c3 <- delimiter ","
    fallbackTerm <- rawTerm h
    c4 <- delimiter ","
    clausesTerm <- rawTerm h
    c5 <- optional $ delimiter ","
    return $ \c1 c2 -> m :< RT.Magic c (RT.MakeSwitch c1 (c2, keyTerm) (c3, fallbackTerm) (c4, clausesTerm) c5)

rawTermMagicFreeVariables :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermMagicFreeVariables h m c = do
  rawTermMagicBase "free-variables" $ do
    codeTerm <- rawTerm h
    c3 <- optional $ delimiter ","
    return $ \c1 c2 -> m :< RT.Magic c (RT.FreeVariables c1 (c2, codeTerm) c3)

rawTermMagicCompileError :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermMagicCompileError h m c = do
  rawTermMagicBase "compile-error" $ do
    msgTerm <- rawTerm h
    c3 <- optional $ delimiter ","
    return $ \c1 c2 -> m :< RT.Magic c (RT.CompileError c1 (c2, msgTerm) c3)

rawTermMagicGetOriginFileName :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermMagicGetOriginFileName _ m c = do
  rawTermMagicBase "get-origin-file-name" $ do
    return $ \c1 c2 -> m :< RT.Magic c (RT.GetOriginFileName c1 c2)

rawTermMagicGetOriginLine :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermMagicGetOriginLine _ m c = do
  rawTermMagicBase "get-origin-line" $ do
    return $ \c1 c2 -> m :< RT.Magic c (RT.GetOriginLine c1 c2)

rawTermMagicGetOriginColumn :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermMagicGetOriginColumn _ m c = do
  rawTermMagicBase "get-origin-column" $ do
    return $ \c1 c2 -> m :< RT.Magic c (RT.GetOriginColumn c1 c2)

rawTermMatch :: Handle -> Hint -> C -> Bool -> Parser (RT.RawTerm, C)
rawTermMatch h m c1 isNoetic = do
  es <- bareSeries1 SE.Comma $ rawTermPartial h
  (patternRowList, c) <- seriesBraceList $ rawTermPatternRow h (length $ SE.extract es)
  return (m :< RT.DataElim c1 isNoetic es patternRowList, c)

rawTermPatternRow :: Handle -> Int -> Parser (RP.RawPatternRow RT.RawTerm, C)
rawTermPatternRow h patternSize = do
  m <- getCurrentHint
  patternList <- bareSeries SE.Comma $ rawTermPattern h
  if SE.isEmpty patternList
    then failure Nothing (S.fromList [asLabel "list of patterns"])
    else do
      let len = length $ SE.extract patternList
      unless (len == patternSize) $ do
        lift $
          raiseError m $
            "The size of the pattern row `"
              <> T.pack (show len)
              <> "` does not match with its input size `"
              <> T.pack (show patternSize)
              <> "`"
      cArrow <- delimiter "=>"
      (body, c) <- rawExpr h
      return ((patternList, cArrow, body), c)

rawTermPattern :: Handle -> Parser ((Hint, RP.RawPattern), C)
rawTermPattern h = do
  mBang <- optional $ delimiter "!"
  m <- getCurrentHint
  (headSymbol, c) <- symbol'
  (headSymbol', c') <-
    if headSymbol == "_"
      then do
        unusedVar <- liftIO $ newAnonymousText (gensymHandle h)
        return (unusedVar, c)
      else extendLocatorSuffix headSymbol c
  let k =
        case mBang of
          Just _ -> VK.markedCopy
          Nothing -> VK.normal
  let c'' = fromMaybe [] mBang ++ c'
  rawTermPatternBasic h m k headSymbol' c''

rawTermMarkedPattern :: Handle -> Parser ((Hint, RP.MarkedPattern), C)
rawTermMarkedPattern h = do
  (isSourceArg, cSource) <- sourceMark SourceAdmissible
  ((m, pat), c) <- rawTermPattern h
  return ((m, (pat, isSourceArg)), cSource ++ c)

rawTermPatternBasic :: Handle -> Hint -> VK.VarKind -> T.Text -> C -> Parser ((Hint, RP.RawPattern), C)
rawTermPatternBasic h m k headSymbol c = do
  if T.null headSymbol
    then rawTermPatternRuneIntro m c
    else rawTermPatternConsOrVar h m k headSymbol c

rawTermPatternRuneIntro :: Hint -> C -> Parser ((Hint, RP.RawPattern), C)
rawTermPatternRuneIntro m c1 = do
  (s, c2) <- rune
  case RU.make s of
    Right r ->
      return ((m, RP.RuneIntro r), c1 ++ c2)
    Left e ->
      lift $ raiseError m e

rawTermPatternConsOrVar :: Handle -> Hint -> VK.VarKind -> T.Text -> C -> Parser ((Hint, RP.RawPattern), C)
rawTermPatternConsOrVar h m k headSymbol c1 = do
  if VK.isMarkedCopy k
    then do
      ensureNotIdentityName m headSymbol
      return ((m, RP.Var k (Bare headSymbol)), c1)
    else do
      name <- interpretName m headSymbol
      (impBinders, cImpBinders) <- rawTermPatternImpBinders h
      let c1' = c1 ++ cImpBinders
      choice
        [ do
            (patArgs, c) <- seriesParen $ rawTermMarkedPattern h
            return ((m, RP.Cons name c1' impBinders (RP.Paren patArgs)), c),
          do
            (kvs, c) <- keyValueArgs $ rawTermPatternKeyValuePair h
            return ((m, RP.Cons name c1' impBinders (RP.Of kvs)), c),
          do
            case impBinders of
              Just _ ->
                return ((m, RP.Cons name c1 impBinders RP.Omitted), cImpBinders)
              Nothing ->
                return ((m, RP.Var k name), c1)
        ]

rawTermPatternImpBinders :: Handle -> Parser (Maybe RP.ImpBinders, C)
rawTermPatternImpBinders h =
  choice
    [ do
        (impBinders, c) <- seriesAngle $ rawTermPatternImpBinder h
        return (Just impBinders, c),
      return (Nothing, [])
    ]

rawTermPatternImpBinder :: Handle -> Parser ((Hint, RawIdent), C)
rawTermPatternImpBinder h = do
  m <- getCurrentHint
  (x, c) <- symbol
  ensureNotIdentityName m x
  ensureNotNumericName m x
  if x /= "_"
    then return ((m, x), c)
    else do
      unusedVar <- liftIO $ newAnonymousText (gensymHandle h)
      return ((m, unusedVar), c)

rawTermPatternKeyValuePair :: Handle -> Parser ((Key, (Hint, C, RP.MarkedPattern)), C)
rawTermPatternKeyValuePair h = do
  mFrom <- getCurrentHint
  (isSourceArg, cSource) <- sourceMark SourceAdmissible
  (from, c1) <- symbol
  choice
    [ do
        c2 <- delimiter ":="
        ((mTo, to), c) <- rawTermPattern h
        return ((from, (mTo, cSource ++ c1 ++ c2, (to, isSourceArg))), c),
      do
        return ((from, (mFrom, cSource, (RP.Var VK.normal (Bare from), isSourceArg))), c1) -- record rhyming
    ]

rawTermIf :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermIf h m c0 = do
  (ifClause, c1) <- rawTermClause h c0
  (elseIfClauseList, c2) <- fmap joinComment $ many $ rawTermKeywordClause h "else-if"
  c3 <- keyword "else"
  (c4, (elseBody, c)) <- betweenBrace $ rawExpr h
  let (elseIfClauseList', elseBody') = adjustComment c1 elseIfClauseList (c2 ++ c3 ++ c4, elseBody)
  return (m :< RT.If ifClause elseIfClauseList' elseBody', c)

adjustComment :: C -> [RT.KeywordClause a] -> RT.EL a -> ([RT.KeywordClause a], RT.EL a)
adjustComment c elseIfClauseList (c', x) = do
  case elseIfClauseList of
    [] ->
      ([], (c ++ c', x))
    clause : rest -> do
      (RT.pushCommentToKeywordClause c clause : rest, (c', x))

joinComment :: [(RT.KeywordClause a, C)] -> ([RT.KeywordClause a], C)
joinComment xs =
  case xs of
    [] ->
      ([], [])
    (clause, c) : rest -> do
      let (y, trail) = joinComment rest
      case y of
        [] ->
          ([clause], c ++ trail)
        clause' : clauseList ->
          (clause : RT.pushCommentToKeywordClause c clause' : clauseList, trail)

rawTermKeywordClause :: Handle -> T.Text -> Parser (RT.KeywordClause RT.RawTerm, C)
rawTermKeywordClause h k = do
  c1 <- keyword k
  cond <- rawTermPartial h
  (c2, (body, c3)) <- betweenBrace $ rawExpr h
  return (((c1, cond), (c2, body)), c3)

rawTermClause :: Handle -> C -> Parser (RT.KeywordClause RT.RawTerm, C)
rawTermClause h c1 = do
  cond <- rawTermPartial h
  (c2, (body, c3)) <- betweenBrace $ rawExpr h
  return (((c1, cond), (c2, body)), c3)

rawTermWhen :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermWhen h m c0 = do
  (whenClause, c) <- rawTermClause h c0
  return (m :< RT.When whenClause, c)

rawTermWith :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermWith h m c0 = do
  (withClause, c) <- rawTermClause h c0
  return (m :< RT.With withClause, c)

rawTermBrace :: Handle -> Parser (RT.RawTerm, C)
rawTermBrace h = do
  m <- getCurrentHint
  (c1, (e, c)) <- betweenBrace $ rawExpr h
  return (m :< RT.Brace c1 e, c)

rawTypeBrace :: Handle -> Parser (RT.RawType, C)
rawTypeBrace h = do
  m <- getCurrentHint
  (c1, (t, c)) <- betweenBrace $ rawType h
  return (m :< RT.TyBrace c1 t, c)

rawTermBoxIntro :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermBoxIntro h m c1 = do
  vs <- bareSeries SE.Comma $ binderName h
  (c2, (e, c)) <- betweenBrace $ rawExpr h
  return (m :< RT.BoxIntro c1 c2 vs e, c)

rawTermBoxIntroLift :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermBoxIntroLift h m c1 = do
  (c2, (e, c)) <- betweenBrace $ rawExpr h
  return (m :< RT.BoxIntroLift c1 c2 e, c)

rawTermEmbedIntro :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermEmbedIntro h m c1 = do
  (c2, (e, c)) <- betweenBrace $ rawExpr h
  return (m :< RT.EmbedIntro c1 c2 e, c)

rawTermCodeIntro :: Handle -> CV.CodeVariant -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermCodeIntro h codeVariant m c1 = do
  (spec, cSpec) <- attrSpec h
  (c2, (e, c)) <- betweenBrace $ rawExpr h
  return (m :< RT.CodeIntro codeVariant spec (c1 ++ cSpec) c2 e, c)

rawTermTauIntro :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermTauIntro h m c1 = do
  (c2, (e, c)) <- betweenBrace $ rawType h
  return (m :< RT.TauIntro c1 (c2, e), c)

rawTermCodeElim :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermCodeElim h m c1 = do
  (c2, (e, c)) <- betweenBrace $ rawExpr h
  return (m :< RT.CodeElim c1 c2 e, c)

rawTypeBox :: Handle -> Parser (RT.RawType, C)
rawTypeBox h = do
  m <- getCurrentHint
  c1 <- delimiter "^"
  (t, c) <- rawType h
  return (m :< RT.Box t, c1 ++ c)

rawTypeBoxNoema :: Handle -> Parser (RT.RawType, C)
rawTypeBoxNoema h = do
  m <- getCurrentHint
  c1 <- delimiter "&"
  (t, c) <- rawType h
  return (m :< RT.BoxNoema t, c1 ++ c)

rawTypeEmbed :: Handle -> Parser (RT.RawType, C)
rawTypeEmbed h = do
  m <- getCurrentHint
  c1 <- delimiter "$"
  (t, c) <- rawType h
  return (m :< RT.Embed t, c1 ++ c)

rawTypeCode :: Handle -> Hint -> S.Set VK.TypeAttr -> C -> Parser (RT.RawType, C)
rawTypeCode h m attrs cAttrs = do
  c1 <- delimiter "'"
  (t, c) <- rawType h
  return (m :< RT.Code attrs t, cAttrs ++ c1 ++ c)

rawTypeOption :: Handle -> Parser (RT.RawType, C)
rawTypeOption h = do
  m <- getCurrentHint
  c1 <- delimiter "?"
  (t, c) <- rawType h
  return (m :< RT.Option t, c1 ++ c)

rawTermAdmit :: Hint -> C -> Parser (RT.RawTerm, C)
rawTermAdmit m c = do
  return (m :< RT.Admit, c)

keyValueArgs :: Parser (a, C) -> Parser (SE.Series a, C)
keyValueArgs p = do
  series Nothing SE.Brace SE.Comma p

foldPiElim ::
  Hint ->
  (RT.RawTerm, C) ->
  [PiElimArgList] ->
  (RT.RawTerm, C)
foldPiElim m (e, c) argListList =
  case argListList of
    [] ->
      (e, c)
    ((mImpArgs, c2, isDestinationCall, expArgs, c3, mDefaultArgs), c1) : rest ->
      foldPiElim m (m :< RT.PiElim e c mImpArgs isDestinationCall c2 expArgs c3 mDefaultArgs, c1) rest

foldTyApp ::
  Hint ->
  (RT.RawType, C) ->
  [(SE.Series RT.RawType, C)] ->
  (RT.RawType, C)
foldTyApp m (t, c) argListList =
  case argListList of
    [] ->
      (t, c)
    (args, c1) : rest ->
      foldTyApp m (m :< RT.TyApp t c args, c1) rest

preBinder :: Handle -> SourceAdmission -> Parser (RawBinder RT.RawType, C)
preBinder h admission = do
  mxc <- binderNameWithSourceMark h admission
  choice
    [ preAscription h mxc,
      preAscription' h mxc
    ]

mandatoryBinder :: Handle -> SourceAdmission -> Parser (RawBinder RT.RawType, C)
mandatoryBinder h admission = do
  mxc <- binderNameWithSourceMark h admission
  preAscription h mxc

binderNameWithSourceMark :: Handle -> SourceAdmission -> Parser ((Hint, VK.VarKind, T.Text), C)
binderNameWithSourceMark h admission = do
  (isSource, c1) <- sourceMark admission
  ((m, k, x), c2) <- binderName h
  return ((m, withSourceMark isSource k, x), c1 ++ c2)

preBinderWithDefault :: Handle -> Parser ((RawBinder RT.RawType, RT.RawTerm), C)
preBinderWithDefault h = do
  ((m, k, x), varC) <- binderName h
  choice
    [ do
        c2 <- delimiter ":="
        (defaultValue, c3) <- rawTerm h
        hole <- liftIO $ RT.createTypeHole (gensymHandle h) m
        let binder = (m, k, x, varC, [], hole)
        return ((binder, defaultValue), c2 ++ c3),
      do
        c1 <- ascription
        (a, c2) <- rawType h
        c3 <- delimiter ":="
        (defaultValue, c4) <- rawTerm h
        let binder = (m, k, x, varC, c1, a)
        return ((binder, defaultValue), c2 ++ c3 ++ c4)
    ]

preAscription :: Handle -> ((Hint, VK.VarKind, T.Text), C) -> Parser (RawBinder RT.RawType, C)
preAscription h ((m, k, x), c1) = do
  c2 <- ascription
  (a, c) <- rawType h
  return ((m, k, x, c1, c2, a), c)

preAscription' :: Handle -> ((Hint, VK.VarKind, T.Text), C) -> Parser (RawBinder RT.RawType, C)
preAscription' h ((m, k, x), c) = do
  hole <- liftIO $ RT.createTypeHole (gensymHandle h) m
  return ((m, k, x, [], [], hole), c)

binderOrType :: Handle -> SourceAdmission -> Parser (RawBinder RT.RawType, C)
binderOrType h admission = do
  (isSource, cSource) <- sourceMark admission
  mBang <- optional $ delimiter "!"
  m <- getCurrentHint
  (headSymbol, cHead) <- symbol'
  (nameText, c1) <- extendLocatorSuffix headSymbol cHead
  let base = withSourceMark isSource $ maybe VK.normal (const VK.markedCopy) mBang
  mColon <- optional ascription
  case mColon of
    Just c2 -> do
      when (doubleColon `T.isInfixOf` nameText) $ do
        lift $ raiseError m "A parameter name cannot be qualified"
      ensureNotIdentityName m nameText
      ensureNotNumericName m nameText
      x <-
        if nameText /= "_"
          then return nameText
          else liftIO $ newAnonymousText (gensymHandle h)
      (t, c) <- rawType h
      return ((m, base, x, cSource ++ fromMaybe [] mBang ++ c1, c2, t), c)
    Nothing -> do
      when (isJust mBang) $ do
        lift $ raiseError m "`!` must be attached to a parameter that has a name"
      x <- liftIO $ newAnonymousText (gensymHandle h)
      (t, c) <- rawType' h m nameText c1
      return ((m, base, x, cSource, [], t), c)

rawTermPiElimExact :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermPiElimExact h m c1 = do
  (e, c) <- rawTerm h
  return (m :< RT.PiElimExact c1 e, c)

rawTermIntrospect :: Handle -> Hint -> C -> Parser (RT.RawTerm, C)
rawTermIntrospect h m c1 = do
  (key, c2) <- symbol
  (clauseList, c) <- seriesBraceList $ rawTermIntrospectiveClause h
  return (m :< RT.Introspect c1 key c2 clauseList, c)

rawTermIntrospectiveClause :: Handle -> Parser ((RT.IntrospectClauseKey, C, RT.RawTerm), C)
rawTermIntrospectiveClause h = do
  mKey <- getCurrentHint
  (s, cKey) <- symbol
  cArrow <- delimiter "=>"
  (body, c) <- rawExpr h
  if s /= "default"
    then return (((mKey, Just s), cKey ++ cArrow, body), c)
    else return (((mKey, Nothing), cKey ++ cArrow, body), c)

rawTermStatic :: Hint -> C -> Parser (RT.RawTerm, C)
rawTermStatic m c1 = do
  mKey <- getCurrentHint
  (key, c) <- symbol
  return (m :< RT.Static c1 mKey (RT.StaticFileKey key), c)

interpretName :: Hint -> T.Text -> Parser Name
interpretName m varText
  | isNumericLike varText =
      return (Bare varText)
  | otherwise =
      interpretNameText m varText

interpretNameText :: Hint -> T.Text -> Parser Name
interpretNameText m nameText = do
  case N.reflect m nameText of
    Left err ->
      lift $ throwError err
    Right name ->
      return name

rawTermTextIntro :: Parser (RT.RawTerm, C)
rawTermTextIntro = do
  m <- getCurrentHint
  (s, c) <- string
  return (m :< RT.String s, c)

rawTypeRune :: Hint -> C -> Parser (RT.RawType, C)
rawTypeRune m c = do
  return (m :< RT.Rune, c)

rawTermRuneIntro :: Parser (RT.RawTerm, C)
rawTermRuneIntro = do
  m <- getCurrentHint
  (s, c) <- rune
  case RU.make s of
    Right r ->
      return (m :< RT.RuneIntro r, c)
    Left e ->
      lift $ raiseError m e

symbolWithLocatorSuffix :: Parser (T.Text, C)
symbolWithLocatorSuffix = do
  (headSymbol, c) <- symbol
  extendLocatorSuffix headSymbol c

extendTermLocatorSuffix :: T.Text -> C -> Parser (T.Text, C, Bool)
extendTermLocatorSuffix headSymbol c = do
  mSep <- optional $ delimiter doubleColon
  case mSep of
    Nothing ->
      return (headSymbol, c, False)
    Just cSep -> do
      (suffix, cSuffix) <- symbol'
      if T.null suffix
        then do
          return (headSymbol, c <> cSep <> cSuffix, True)
        else do
          (suffix', cRest, hasMetaDelimiter) <- extendTermLocatorSuffix suffix cSuffix
          return (headSymbol <> doubleColon <> suffix', c <> cSep <> cRest, hasMetaDelimiter)

extendLocatorSuffix :: T.Text -> C -> Parser (T.Text, C)
extendLocatorSuffix headSymbol c = do
  mSep <- optional $ delimiter doubleColon
  case mSep of
    Nothing ->
      return (headSymbol, c)
    Just cSep -> do
      (suffix, cSuffix) <- symbol
      (suffix', cRest) <- extendLocatorSuffix suffix cSuffix
      return (headSymbol <> doubleColon <> suffix', c <> cSep <> cRest)

var :: Handle -> Parser ((Hint, T.Text), C)
var h = do
  m <- getCurrentHint
  (x, c) <- symbol
  ensureNotIdentityName m x
  if x /= "_"
    then return ((m, x), c)
    else do
      unusedVar <- liftIO $ newAnonymousText (gensymHandle h)
      return ((m, unusedVar), c)

binderName :: Handle -> Parser ((Hint, VK.VarKind, T.Text), C)
binderName h = do
  mBang <- optional $ delimiter "!"
  m <- getCurrentHint
  (x, c) <- symbol
  ensureNotIdentityName m x
  ensureNotNumericName m x
  let k = maybe VK.normal (const VK.markedCopy) mBang
  let c' = fromMaybe [] mBang ++ c
  if x /= "_"
    then return ((m, k, x), c')
    else do
      unusedVar <- liftIO $ newAnonymousText (gensymHandle h)
      return ((m, k, unusedVar), c')

ascription :: Parser C
ascription =
  delimiter ":"

data SourceAdmission
  = SourceAdmissible
  | SourceInadmissible

sourceMark :: SourceAdmission -> Parser (Bool, C)
sourceMark admission = do
  m <- getCurrentHint
  mSource <- optional $ delimiter "+"
  case (mSource, admission) of
    (Just _, SourceInadmissible) ->
      lift $ raiseError m "`+` cannot be used in this position"
    (Just c, SourceAdmissible) ->
      return (True, c)
    (Nothing, _) ->
      return (False, [])

sourceArgMark :: Parser (Bool, C)
sourceArgMark = do
  mSource <- optional $ delimiter "~"
  return (isJust mSource, fromMaybe [] mSource)

withSourceMark :: Bool -> VK.VarKind -> VK.VarKind
withSourceMark isSource k =
  if isSource then VK.withSource k else k

baseName :: Parser (BN.BaseName, C)
baseName = do
  m <- getCurrentHint
  (rawName, c) <- lexeme $ takeWhile1P (Just "name") (`S.notMember` nonBaseNameCharSet)
  case BN.reflect m rawName of
    Left err ->
      lift $ throwError err
    Right name -> do
      ensureNotIdentityName m rawName
      ensureNotNumericName m rawName
      return (name, c)

ensureNotIdentityName :: Hint -> T.Text -> Parser ()
ensureNotIdentityName m name = do
  when (name == BN.reify BN.this) $ do
    lift $ raiseError m "`this` is reserved"

ensureNotNumericName :: Hint -> T.Text -> Parser ()
ensureNotNumericName m name = do
  when (isNumericLike name) $ do
    lift $ raiseError m $ "`" <> name <> "` reads as a numeric literal and cannot be used as a name"

keyword :: T.Text -> Parser C
keyword expected = do
  fmap snd $ lexeme $ try $ do
    _ <- chunk expected
    label (T.unpack expected) $ notFollowedBy symbol

rune :: Parser (T.Text, C)
rune =
  lexeme $ do
    _ <- char '`'
    runeInner []

runeInner :: [Char] -> Parser T.Text
runeInner acc = do
  c <- anySingle
  case c of
    '\\' -> do
      c' <- anySingle
      if c' == '`'
        then runeInner (c' : acc)
        else runeInner (c' : '\\' : acc)
    '`' ->
      return $ T.pack $ Prelude.reverse acc
    _ ->
      runeInner (c : acc)

betweenParen :: Parser a -> Parser (C, (a, C))
betweenParen p = do
  c1 <- delimiter "("
  v <- p
  c2 <- delimiter ")"
  return (c1, (v, c2))

betweenBrace :: Parser a -> Parser (C, (a, C))
betweenBrace p = do
  c1 <- delimiter "{"
  v <- p
  c2 <- delimiter "}"
  return (c1, (v, c2))

betweenBrace' :: Parser a -> Parser (Block' a)
betweenBrace' p = do
  c1 <- delimiter "{"
  v <- p
  loc <- getCurrentLoc
  c2 <- delimiter "}"
  return (c1, (v, loc, c2))

{-# INLINE nonBaseNameCharSet #-}
nonBaseNameCharSet :: S.Set Char
nonBaseNameCharSet =
  S.insert nsSepChar nonSymbolCharSet
