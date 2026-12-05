module Language.RawTerm.RawStmt.ToDoc (toText, ImportInfo (..)) where

import Control.Monad
import Data.Bifunctor
import Data.Text qualified as T
import Language.Common.BaseName qualified as BN
import Language.Common.BodyPath qualified as BP
import Language.Common.Const (doubleColon)
import Language.Common.ExternalName qualified as EN
import Language.Common.ForeignCodType qualified as FCT
import Language.Common.GlobalLocator qualified as GL
import Language.Common.ModuleAlias qualified as MA
import Language.Common.NominalTag (NominalTag, isTermTag)
import Language.Common.NominalTag qualified as NT
import Language.Common.RuleKind qualified as RK
import Language.Common.StmtKind qualified as SK
import Language.Common.UnusedGlobalLocators (UnusedGlobalLocators, isUsedGL)
import Language.Common.UnusedImportAliases (UnusedImportAliases, isUsedImportAlias)
import Language.RawTerm.Name qualified as N
import Language.RawTerm.RawStmt
import Language.RawTerm.RawTerm qualified as RT
import Language.RawTerm.RawTerm.ToDoc qualified as RT
import Logger.Hint
import PrettyPrinter.Doc qualified as D
import PrettyPrinter.Piece qualified as PI
import SyntaxTree.C
import SyntaxTree.C.ToDoc qualified as C
import SyntaxTree.Series (Series (hasOptionalSeparator))
import SyntaxTree.Series qualified as SE
import SyntaxTree.Series.ToDoc qualified as SE

data ImportInfo = ImportInfo
  { presetLocators :: [T.Text],
    redundantImportAliases :: [BN.BaseName],
    unusedImportAliases :: UnusedImportAliases,
    unusedGlobalLocators :: UnusedGlobalLocators
  }

type TopDoc =
  (Maybe D.Doc, C)

type CommentedDoc =
  (D.Doc, C)

toText :: ImportInfo -> (C, RawProgram) -> T.Text
toText importInfo (c1, RawProgram m importList requireList stmtList) = do
  let (requireList', cRequire) = mergeRequireList m requireList
  let (importList', cImport) = mergeImportList m importList
  let (requireOrNone', c2) = second (++ cRequire) $ topDocFromRequire requireList'
  let (importOrNone', c3) = second (++ cImport) $ topDocFromImport importInfo importList'
  let stmtList' = map (first (Just . docFromStmt)) stmtList
  let program' = (requireOrNone', c2) : (importOrNone', c3) : stmtList'
  D.layout $ docFromTopDocList c1 program'

topDocFromRequire :: RawRequire -> TopDoc
topDocFromRequire (RawRequire c _ requireItemList _) = do
  if SE.isEmpty requireItemList
    then (Nothing, c)
    else do
      let requireDoc =
            attachStmtComment c $
              D.join
                [ D.text "require ",
                  SE.toDoc $ SE.assoc $ commentedDocFromRequireItem <$> nubRequire (sortRequire requireItemList)
                ]
      (Just requireDoc, [])

sortRequire :: SE.Series RawRequireItem -> SE.Series RawRequireItem
sortRequire =
  SE.sortSeriesBy compareRequire

nubRequire :: SE.Series RawRequireItem -> SE.Series RawRequireItem
nubRequire =
  SE.nubSeriesBy $ \(RawRequireItem _ name1) (RawRequireItem _ name2) -> name1 == name2

compareRequire :: RawRequireItem -> RawRequireItem -> Ordering
compareRequire (RawRequireItem _ name1) (RawRequireItem _ name2) =
  compare name1 name2

commentedDocFromRequireItem :: RawRequireItem -> CommentedDoc
commentedDocFromRequireItem (RawRequireItem _ name) =
  (D.text name, [])

docFromTopDocList :: C -> [TopDoc] -> D.Doc
docFromTopDocList c docList =
  case docList of
    [] ->
      RT.attachLeadingComment c D.Nil
    [(Nothing, c')] ->
      RT.attachLeadingComment (c ++ c') D.Nil
    [(Just doc, c')] ->
      if isBlank c'
        then RT.attachLeadingComment c $ D.join [doc, D.line]
        else RT.attachLeadingComment c $ D.join [doc, D.line, docFromTopDocList c' []]
    (Nothing, c') : rest ->
      docFromTopDocList (c ++ c') rest
    (Just doc, c') : rest -> do
      RT.attachLeadingComment c $ D.join [doc, D.line, docFromTopDocList c' rest]

topDocFromImport :: ImportInfo -> RawImport -> TopDoc
topDocFromImport importInfo importStmt = do
  let (RawImport c _ importItemList _) = importStmt
  if isImportEmpty importStmt
    then (Nothing, c)
    else do
      let filteredItemList = SE.compressEither (fmap (filterImport importInfo) importItemList)
      let importItemList' = normalizeImportItem <$> filteredItemList
      let importItemList'' = SE.assoc $ commentedDocFromImportItem <$> sortImport importItemList'
      if SE.isEmpty importItemList''
        then (Nothing, c)
        else do
          let importDoc =
                attachStmtComment c $
                  D.join
                    [ D.text "import ",
                      SE.toDoc importItemList''
                    ]
          (Just importDoc, [])

filterImport :: ImportInfo -> RawImportItem -> Either C RawImportItem
filterImport importInfo = do
  filterUnused importInfo >=> filterRedundant importInfo

filterUnused :: ImportInfo -> RawImportItem -> Either C RawImportItem
filterUnused importInfo rawImportItem = do
  case rawImportItem of
    RawStaticFileKey {} ->
      return rawImportItem
    RawConditionalImport m cIf condition thenBranch cElse elseSeries ->
      filterBranches (filterUnusedInBranch importInfo) m cIf condition thenBranch cElse elseSeries
    RawImportItem m (loc, c) entries -> do
      if isUsedGL (unusedGlobalLocators importInfo) loc
        then do
          let entries' = SE.filter (entryIsUsed importInfo) entries
          return $ RawImportItem m (loc, c) entries'
        else Left $ c ++ SE.comments entries

filterUnusedInBranch :: ImportInfo -> RawImportItem -> Either C RawImportItem
filterUnusedInBranch importInfo rawImportItem = do
  case rawImportItem of
    RawStaticFileKey {} ->
      return rawImportItem
    RawConditionalImport m cIf condition thenBranch cElse elseSeries ->
      filterBranches (filterUnusedInBranch importInfo) m cIf condition thenBranch cElse elseSeries
    RawImportItem m (loc, c) entries -> do
      let entries' = SE.filter (entryIsUsed importInfo) entries
      if null (SE.extract entries')
        then Left $ c ++ SE.comments entries'
        else return $ RawImportItem m (loc, c) entries'

entryIsUsed :: ImportInfo -> RawImportEntry -> Bool
entryIsUsed importInfo entry =
  case entry of
    RawImportName _ bp asClauseOrNone ->
      isUsedImportAlias (unusedImportAliases importInfo) $ importEntryAlias bp asClauseOrNone
    RawImportWildcard _ (RawAsClause _ _ _ importAlias) ->
      isUsedImportAlias (unusedImportAliases importInfo) importAlias

filterRedundant :: ImportInfo -> RawImportItem -> Either C RawImportItem
filterRedundant importInfo item = do
  case item of
    RawStaticFileKey {} ->
      return item
    RawConditionalImport m cIf condition thenBranch cElse elseSeries ->
      filterBranches (filterRedundant importInfo) m cIf condition thenBranch cElse elseSeries
    RawImportItem m (loc, c) entries -> do
      let entries' = SE.filter (not . isRedundantEntry importInfo) entries
      let isLocatorRedundant = loc `elem` presetLocators importInfo
      if null (SE.extract entries') && (isLocatorRedundant || not (null (SE.extract entries)))
        then Left $ c ++ SE.comments entries'
        else return $ RawImportItem m (loc, c) entries'

filterBranches ::
  (RawImportItem -> Either C RawImportItem) ->
  Hint ->
  C ->
  (Hint, T.Text, C) ->
  (SE.Series RawImportItem, C) ->
  C ->
  SE.Series RawImportItem ->
  Either C RawImportItem
filterBranches filterItem m cIf condition@(_, _, cCapability) (thenSeries, cThen) cElse elseSeries = do
  let thenSeries' = SE.compressEither $ fmap filterItem thenSeries
  let elseSeries' = SE.compressEither $ fmap filterItem elseSeries
  if areBranchesEmpty thenSeries' elseSeries' && not (areBranchesEmpty thenSeries elseSeries)
    then Left $ cIf ++ cCapability ++ SE.comments thenSeries' ++ cThen ++ cElse ++ SE.comments elseSeries'
    else return $ RawConditionalImport m cIf condition (thenSeries', cThen) cElse elseSeries'

areBranchesEmpty :: SE.Series RawImportItem -> SE.Series RawImportItem -> Bool
areBranchesEmpty thenSeries elseSeries =
  null (SE.extract thenSeries) && null (SE.extract elseSeries)

isRedundantEntry :: ImportInfo -> RawImportEntry -> Bool
isRedundantEntry importInfo entry =
  case entry of
    RawImportName _ bp asClauseOrNone ->
      importEntryAlias bp asClauseOrNone `elem` redundantImportAliases importInfo
    RawImportWildcard {} ->
      False

sortImport :: SE.Series RawImportItem -> SE.Series RawImportItem
sortImport series = do
  let series' = SE.sortSeriesBy compareImport series
  nubImportEntries . sortImportEntries <$> series' {SE.elems = mergeAdjacentImport (SE.elems series')}

compareImport :: RawImportItem -> RawImportItem -> Ordering
compareImport item1 item2 =
  case (item1, item2) of
    (RawImportItem _ (loc1, _) _, RawImportItem _ (loc2, _) _) ->
      compare (importSortKey loc1) (importSortKey loc2)
    (RawImportItem {}, RawStaticFileKey {}) ->
      LT
    (RawStaticFileKey {}, RawImportItem {}) ->
      GT
    (RawConditionalImport _ _ (_, cap1, _) _ _ _, RawConditionalImport _ _ (_, cap2, _) _ _ _) ->
      compare cap1 cap2
    (RawConditionalImport {}, _) ->
      GT
    (_, RawConditionalImport {}) ->
      LT
    (RawStaticFileKey {}, RawStaticFileKey {}) ->
      EQ

importSortKey :: T.Text -> (Bool, T.Text)
importSortKey loc =
  ((MA.reify MA.thisModuleAlias <> doubleColon) `T.isPrefixOf` loc, loc)

normalizeImportItem :: RawImportItem -> RawImportItem
normalizeImportItem item =
  case item of
    RawImportItem m (loc, c) entries ->
      RawImportItem m (GL.normalizeText m loc, c) entries
    RawStaticFileKey {} ->
      item
    RawConditionalImport m cIf capability (thenSeries, cThen) cElse elseSeries ->
      RawConditionalImport m cIf capability (normalizeImportItem <$> thenSeries, cThen) cElse (normalizeImportItem <$> elseSeries)

mergeAdjacentImport :: [(C, RawImportItem)] -> [(C, RawImportItem)]
mergeAdjacentImport importList = do
  case importList of
    [] ->
      []
    [item] ->
      [item]
    (c1, item1) : (c2, item2) : rest -> do
      case (item1, item2) of
        (RawStaticFileKey m1 c1' ks1, RawStaticFileKey _ c2' ks2) -> do
          let item = RawStaticFileKey m1 (c1' ++ c2') (SE.appendLeftBiased ks1 ks2)
          mergeAdjacentImport $ (c1 ++ c2, item) : rest
        (RawImportItem m1 (locator1, c1') entries1, RawImportItem _ (locator2, c2') entries2)
          | locator1 == locator2 -> do
              let entries = SE.appendLeftBiased entries1 entries2
              let item = RawImportItem m1 (locator1, c1' ++ c2') entries
              mergeAdjacentImport $ (c1 ++ c2, item) : rest
        _ ->
          (c1, item1) : mergeAdjacentImport ((c2, item2) : rest)

importEntryKey :: RawImportEntry -> (Int, T.Text, T.Text)
importEntryKey entry =
  case entry of
    RawImportWildcard _ (RawAsClause _ _ _ importAlias) ->
      (0, BN.reify importAlias, "")
    RawImportName _ bp asClauseOrNone ->
      (1, BP.reify bp, maybe "" (\(RawAsClause _ _ _ importAlias) -> BN.reify importAlias) asClauseOrNone)

sortImportEntries :: RawImportItem -> RawImportItem
sortImportEntries rawImportItem = do
  case rawImportItem of
    RawImportItem m locator entries -> do
      let cmp x y = compare (importEntryKey x) (importEntryKey y)
      RawImportItem m locator $ SE.sortSeriesBy cmp entries
    RawStaticFileKey m c ks -> do
      let cmp (_, x) (_, y) = compare x y
      RawStaticFileKey m c $ SE.sortSeriesBy cmp ks
    RawConditionalImport m cIf capability (thenSeries, cThen) cElse elseSeries ->
      RawConditionalImport m cIf capability (sortImport thenSeries, cThen) cElse (sortImport elseSeries)

nubImportEntries :: RawImportItem -> RawImportItem
nubImportEntries rawImportItem = do
  case rawImportItem of
    RawImportItem m locator entries -> do
      let eq x y = importEntryKey x == importEntryKey y
      RawImportItem m locator $ SE.nubSeriesBy eq entries
    RawStaticFileKey m c ks -> do
      let eq (_, x) (_, y) = x == y
      RawStaticFileKey m c $ SE.nubSeriesBy eq ks
    RawConditionalImport {} ->
      rawImportItem

commentedDocFromImportItem :: RawImportItem -> CommentedDoc
commentedDocFromImportItem rawImportItem = do
  case rawImportItem of
    RawImportItem _ (item, c) entries -> do
      if SE.isEmpty entries
        then (D.text item, c)
        else do
          let entries' = SE.pushComment c entries
          let entries'' = SE.toDoc $ fmap docFromImportEntry entries'
          (D.join [D.text item, D.text " ", entries''], [])
    RawStaticFileKey _ c ks -> do
      if SE.isEmpty ks
        then (D.Nil, c)
        else do
          let ks' = D.text . snd <$> SE.pushComment c ks
          (D.join [D.text "static-file", D.text " ", SE.toDoc ks'], [])
    RawConditionalImport _ cIf (_, capability, cCapability) (thenSeries, cThen) cElse elseSeries -> do
      let thenDoc = SE.toDoc $ SE.assoc $ commentedDocFromImportItem <$> SE.pushComment cCapability thenSeries
      let elseDoc = SE.toDoc $ SE.assoc $ commentedDocFromImportItem <$> SE.pushComment (joinComments cThen cElse) elseSeries
      let doc =
            D.join
              [ D.text "if ",
                D.text capability,
                D.text " ",
                thenDoc,
                D.text " else ",
                elseDoc
              ]
      (attachStmtComment cIf doc, [])

docFromImportEntry :: RawImportEntry -> D.Doc
docFromImportEntry entry =
  case entry of
    RawImportName _ bp asClauseOrNone ->
      docFromEntryAsClause (BP.reify bp) asClauseOrNone
    RawImportWildcard _ asClause ->
      docFromEntryAsClause "*" (Just asClause)

docFromEntryAsClause :: T.Text -> Maybe RawAsClause -> D.Doc
docFromEntryAsClause original asClauseOrNone =
  case asClauseOrNone of
    Nothing ->
      D.text original
    Just (RawAsClause beforeAs afterAs _ importAlias) ->
      RT.attachComment (beforeAs ++ afterAs) $
        D.join [D.text original, D.text " as ", D.text (BN.reify importAlias)]

docFromStmt :: RawStmt -> D.Doc
docFromStmt stmt =
  case stmt of
    RawStmtDefineTerm c stmtKind def -> do
      let keyword = case stmtKind of
            SK.Inline
              | RT.isConstLike (RT.geist def) ->
                  "constant"
            _ ->
              SK.toText stmtKind
      RT.docFromDef (RT.docFromName . N.Bare) RT.docFromDefaultParam keyword c (fmap BN.reify def)
    RawStmtDefineAlias c def -> do
      RT.docFromTypeDef (RT.docFromName . N.Bare) "alias" c (fmap BN.reify def)
    RawStmtDefineData c1 _ (dataName, c2) paramsOrNone consInfo _ -> do
      attachStmtComment (c1 ++ c2) $
        D.join
          [ D.text "data ",
            D.text (BN.reify dataName),
            docFromDataParams paramsOrNone,
            D.text " ",
            SE.toDoc $ fmap docFromConsInfo consInfo
          ]
    RawStmtDefineResource c1 _ isActual (name, c2) discarder copier resourceSize trailingComment -> do
      let series =
            SE.Series
              { elems = [discarder, copier, resourceSize],
                trailingComment,
                prefix = Nothing,
                container = Just SE.Brace,
                separator = SE.Comma,
                hasOptionalSeparator = True
              }
      attachStmtComment (c1 ++ c2) $
        PI.arrange
          [ PI.horizontal $ D.text $ if isActual then "resource-actual" else "resource",
            PI.horizontal $ D.text $ BN.reify name,
            PI.inject $ SE.toDoc $ fmap RT.toDoc series
          ]
    RawStmtTrope c1 _ (name, c2) tropeEntryList _ -> do
      attachStmtComment (c1 ++ c2) $
        PI.arrange
          [ PI.horizontal $ D.text "trope",
            PI.horizontal $ D.text $ BN.reify name,
            PI.inject $ docFromTropeEntryBlock tropeEntryList
          ]
    RawStmtRule kind c1 _ (name, c2) (ct, leaf, _) (cn, node, _) (cr, root, _) trailingComment _ -> do
      let k = RK.toText kind
      let series =
            SE.Series
              { elems = [(ct, leaf), (cn, node), (cr, root)],
                trailingComment,
                prefix = Nothing,
                container = Just SE.Brace,
                separator = SE.Comma,
                hasOptionalSeparator = True
              }
      attachStmtComment (c1 ++ c2) $
        PI.arrange
          [ PI.horizontal $ D.text k,
            PI.horizontal $ D.text (BN.reify name),
            PI.inject $ SE.toDoc $ fmap RT.toDoc series
          ]
    RawStmtNominal c _ geistList -> do
      attachStmtComment c $
        D.join
          [ D.text "nominal ",
            SE.toDoc $ fmap docFromNominalGeist geistList
          ]
    RawStmtForeign c foreignList -> do
      let foreignList' = SE.toDoc $ fmap docFromForeignItem foreignList
      attachStmtComment c $
        D.join
          [ D.text "foreign ",
            foreignList'
          ]
    RawStmtExpose c exposeList -> do
      let exposeList' = SE.toDoc $ fmap docFromExposeItem exposeList
      attachStmtComment c $
        D.join
          [ D.text "expose ",
            exposeList'
          ]
    RawStmtNamespace c1 _ (name, c2) c3 stmtList _ -> do
      attachStmtComment (c1 ++ c2) $
        D.join
          [ D.text "namespace ",
            D.text (BN.reify name),
            D.text " {",
            D.nest D.indent $ D.join [D.line, docFromNamespaceBody c3 stmtList],
            D.line,
            D.text "}"
          ]

docFromNamespaceBody :: C -> [(RawStmt, C)] -> D.Doc
docFromNamespaceBody c stmtList =
  case stmtList of
    [] ->
      RT.attachLeadingComment c D.Nil
    [(stmt, c')] ->
      RT.attachLeadingComment c $ D.join [docFromStmt stmt, C.toDoc c']
    (stmt, c') : rest ->
      RT.attachLeadingComment c $ D.join [docFromStmt stmt, D.line, docFromNamespaceBody c' rest]

docFromExposeItem :: RawExposeItem -> D.Doc
docFromExposeItem (RawExposeItem _ (name, cName) asClause) = do
  case asClause of
    Nothing ->
      D.text (N.showName name)
    Just (cAs, (EN.ExternalName extName, _)) ->
      RT.attachComment (cName ++ cAs) $
        D.join [D.text (N.showName name), D.text " as ", D.text extName]

docFromForeignItem :: RawForeignItem -> D.Doc
docFromForeignItem (RawForeignItemF _ name cName sig) = do
  let cSig =
        case sig of
          RawForeignFunction _ cArgs cArrow _ ->
            cArgs ++ cArrow
          RawForeignVariable cColon _ ->
            cColon
  RT.attachComment (cName ++ cSig) $ D.join [D.text (EN.reify name), docFromForeignSignature sig]

docFromForeignSignature :: RawForeignSignatureF RT.RawType -> D.Doc
docFromForeignSignature sig =
  case sig of
    RawForeignFunction args _ _ cod -> do
      let args' = SE.toDoc $ fmap RT.docFromType args
      let cod' =
            case cod of
              FCT.Cod c ->
                RT.docFromType c
              FCT.Void ->
                D.text "void"
      D.join [args', D.text " -> ", cod']
    RawForeignVariable _ t ->
      D.join [D.text ": ", RT.docFromType t]

docFromTropeEntry :: C -> RawTropeEntry -> D.Doc
docFromTropeEntry c tropeEntry =
  D.join [C.toDoc c, RT.docFromDef docFromTropeTarget RT.docFromNominalDefaultParam "template" [] tropeEntry]

docFromTropeTarget :: RawTropeTarget -> D.Doc
docFromTropeTarget (name, (targetArgs, c)) =
  PI.arrange
    [ PI.inject $ RT.docFromName name,
      PI.inject $ RT.attachComment c $ SE.toDoc $ fmap RT.docFromType targetArgs
    ]

docFromTropeEntryBlock :: SE.Series (RawTropeEntry) -> D.Doc
docFromTropeEntryBlock tropeEntryList = do
  D.join
    [ D.text "{",
      D.nest D.indent $ D.join [D.line, docFromTropeEntryItems $ SE.elems tropeEntryList, C.toDoc $ SE.trailingComment tropeEntryList],
      D.line,
      D.text "}"
    ]

docFromTropeEntryItems :: [(C, RawTropeEntry)] -> D.Doc
docFromTropeEntryItems entries =
  case entries of
    [] ->
      D.Nil
    [(c, tropeEntry)] ->
      docFromTropeEntry c tropeEntry
    (c, tropeEntry) : rest ->
      D.join [docFromTropeEntry c tropeEntry, D.line, docFromTropeEntryItems rest]

docFromDataParams :: Maybe (RT.Params RT.RawType) -> D.Doc
docFromDataParams paramsOrNone =
  case paramsOrNone of
    Nothing ->
      D.Nil
    Just params -> do
      RT.docFromParams params

docFromConsInfo :: RawConsInfo BN.BaseName -> D.Doc
docFromConsInfo (RawConsInfo {name = consName, impParams, expParams}) = do
  let consName' = D.text (BN.reify consName)
  D.join [consName', RT.docFromImpParams impParams, RT.docFromConsParams expParams]

docFromNominalGeist :: (NominalTag, RT.RawNominalGeist BN.BaseName, Loc) -> D.Doc
docFromNominalGeist (tag, geist, _) = do
  let docFromTaggedGeist = if isTermTag tag then RT.docFromGeist else RT.docFromSimpleGeist
  PI.arrange
    [ PI.horizontal $ D.text (NT.toText tag),
      PI.inject $ docFromTaggedGeist (D.text . BN.reify) RT.docFromNominalDefaultParam geist
    ]

attachStmtComment :: C -> D.Doc -> D.Doc
attachStmtComment c doc =
  D.join [C.toHoistedDoc c, doc]
