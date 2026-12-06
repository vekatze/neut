module Command.Common.ExposedName (findConflicts) where

import App.Error qualified as E
import Data.HashMap.Strict qualified as Map
import Data.HashSet qualified as S
import Data.List qualified as List
import Kernel.Common.Allocator (allocatorFunctionNames)
import Kernel.Common.Cache qualified as Cache
import Kernel.Common.Handle.Global.ModulePath qualified as ModulePath
import Kernel.Parse.Parse (SourceUnit)
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.ExternalName qualified as EN
import Language.Common.Foreign qualified as F
import Language.Term.Stmt (StmtF (StmtExpose, StmtForeign))
import Language.WeakTerm.WeakStmt (WeakStmt (WeakStmtExpose, WeakStmtForeign))
import Logger.Hint

type ExposedName =
  (Hint, DD.DefiniteDescription, EN.ExternalName)

findConflicts :: ModulePath.ModulePathMap -> [SourceUnit (Either Cache.DefinitionCache ([WeakStmt], a), b)] -> [E.Error]
findConflicts modulePathMap sourceUnits = do
  let exposedNameList = List.sortOn getSourcePosition $ concatMap getExposedNames sourceUnits
  let foreignNameSet = S.fromList $ concatMap getForeignNames sourceUnits
  let allocatorNameSet = S.fromList allocatorFunctionNames
  findConflicts' modulePathMap Map.empty exposedNameList
    ++ concatMap (findDeclaredConflict foreignNameSet allocatorNameSet) exposedNameList

findDeclaredConflict :: S.HashSet EN.ExternalName -> S.HashSet EN.ExternalName -> ExposedName -> [E.Error]
findDeclaredConflict foreignNameSet allocatorNameSet (m, _, extName)
  | S.member extName allocatorNameSet =
      [E.newError m $ "`" <> EN.reify extName <> "` is already declared as an allocator function"]
  | S.member extName foreignNameSet =
      [E.newError m $ "`" <> EN.reify extName <> "` is already declared by a `foreign`"]
  | otherwise =
      []

getForeignNames :: SourceUnit (Either Cache.DefinitionCache ([WeakStmt], a), b) -> [EN.ExternalName]
getForeignNames (_, _, (_, (cacheOrStmtList, _))) =
  case cacheOrStmtList of
    Left cache ->
      [name | StmtForeign foreignList <- Cache.stmtList cache, F.Foreign _ name _ <- foreignList]
    Right (stmtList, _) ->
      [name | WeakStmtForeign foreignList <- stmtList, F.Foreign _ name _ <- foreignList]

getSourcePosition :: ExposedName -> (FilePath, Loc)
getSourcePosition (m, _, _) =
  (hintFilePath m, hintLocation m)

getExposedNames :: SourceUnit (Either Cache.DefinitionCache ([WeakStmt], a), b) -> [ExposedName]
getExposedNames (_, _, (_, (cacheOrStmtList, _))) =
  case cacheOrStmtList of
    Left cache ->
      [(m, dd, extName) | StmtExpose exportList <- Cache.stmtList cache, (SavedHint m, dd, extName, _) <- exportList]
    Right (stmtList, _) ->
      [(m, dd, extName) | WeakStmtExpose exportList <- stmtList, (m, dd, extName) <- exportList]

findConflicts' :: ModulePath.ModulePathMap -> Map.HashMap EN.ExternalName DD.DefiniteDescription -> [ExposedName] -> [E.Error]
findConflicts' modulePathMap found exposedNameList =
  case exposedNameList of
    [] ->
      []
    (m, dd, extName) : rest ->
      case Map.lookup extName found of
        Just ddExposed ->
          makeConflictError modulePathMap m ddExposed extName : findConflicts' modulePathMap found rest
        Nothing ->
          findConflicts' modulePathMap (Map.insert extName dd found) rest

makeConflictError :: ModulePath.ModulePathMap -> Hint -> DD.DefiniteDescription -> EN.ExternalName -> E.Error
makeConflictError modulePathMap m ddExposed extName =
  E.newError m $
    "`"
      <> EN.reify extName
      <> "` is already exposed by `"
      <> ModulePath.renderCanonicalDD modulePathMap ddExposed
      <> "`"
