module Kernel.Parse.Internal.Discern.Rule (defineRule) where

import Language.Common.AttrSpec qualified as AS
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.RuleKind (RuleKind)
import Language.Common.StmtKind qualified as SK
import Language.RawTerm.RawStmt
import Language.RawTerm.RawTerm qualified as RT
import Logger.Hint

defineRule ::
  RuleKind ->
  Hint ->
  DD.DefiniteDescription ->
  (RT.RawTerm, RT.RawType) ->
  (RT.RawTerm, RT.RawType) ->
  (RT.RawTerm, RT.RawType) ->
  Loc ->
  [PostRawStmt]
defineRule kind m name (leaf, leafType) (node, nodeType) (root, rootType) loc = do
  let leafDef = makeDef m (DD.getLeafDD name) leaf leafType loc
  let nodeDef = makeDef m (DD.getNodeDD name) node nodeType loc
  let rootDef = makeDef m (DD.getRootDD name) root rootType loc
  [PostRawStmtRule kind m name, leafDef, nodeDef, rootDef]

makeDef :: Hint -> DD.DefiniteDescription -> RT.RawTerm -> RT.RawType -> Loc -> PostRawStmt
makeDef m name e t loc = do
  let m' = blur m
  let rawDef =
        RT.RawDef
          { geist =
              RT.RawGeist
                { hint = m',
                  name = (name, []),
                  isConstLike = False,
                  isDestinationPassing = False,
                  typeAttrs = AS.empty,
                  impParams = RT.emptyImpParams,
                  defaultParams = RT.emptyDefaultParams,
                  expParams = RT.emptyParams,
                  cod = ([], t)
                },
            leadingComment = [],
            body = e,
            trailingComment = [],
            endLoc = loc
          }
  PostRawStmtDefineTerm SK.DefineMeta rawDef
