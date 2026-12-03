module Kernel.Clarify.Internal.Utility
  ( Handle,
    MuxSpec (..),
    new,
    returnIntComp,
    toDiscardApp,
    toDiscardAppWith,
    toDiscardInPlaceAppWith,
    toCopyApp,
    toCopyAppWith,
    toCopyIntoApp,
    bindLet,
    bindLetWithReducibility,
    registerMux,
    makeMuxStmt,
    getEnumElim,
  )
where

import Data.Containers.ListUtils (nubOrdOn)
import Data.IntMap qualified as IntMap
import Gensym.Handle qualified as Gensym
import Kernel.Clarify.Internal.Handle.AuxEnv qualified as AuxEnv
import Language.Common.CreateSymbol qualified as Gensym
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.Ident
import Language.Common.Ident.Reify
import Language.Common.Opacity qualified as O
import Language.Common.SlotSize
import Language.Comp.Comp qualified as C
import Language.Comp.CreateVar qualified as Gensym
import Language.Comp.EnumCase
import Language.Comp.EnumCase qualified as EC
import Language.Comp.Selector qualified as Selector
import Language.Comp.Subst qualified as Subst

data Handle = Handle
  { gensymHandle :: Gensym.Handle,
    substHandle :: Subst.Handle,
    auxEnvHandle :: AuxEnv.Handle
  }

new :: Gensym.Handle -> Subst.Handle -> AuxEnv.Handle -> Handle
new gensymHandle substHandle auxEnvHandle = do
  Handle {..}

-- toDiscardApp h x t ~>
--   bind mux := t in
--   mux @ (0, x, 1)
toDiscardApp :: Handle -> C.Value -> C.Comp -> IO C.Comp
toDiscardApp h v t = do
  toDiscardAppWith h False v t

toDiscardAppWith :: Handle -> C.ForceInline -> C.Value -> C.Comp -> IO C.Comp
toDiscardAppWith h forceInline v t = do
  callMux h forceInline Selector.discardSelector v C.true t

toDiscardInPlaceAppWith :: Handle -> C.ForceInline -> C.Value -> C.Comp -> IO C.Comp
toDiscardInPlaceAppWith h forceInline v t = do
  callMux h forceInline Selector.discardSelector v C.false t

-- toCopyApp h x t ~>
--   bind mux := t in
--   mux @ (1, x, null)
toCopyApp :: Handle -> C.Value -> C.Comp -> IO C.Comp
toCopyApp h v t = do
  toCopyAppWith h False v t

toCopyAppWith :: Handle -> C.ForceInline -> C.Value -> C.Comp -> IO C.Comp
toCopyAppWith h forceInline v t = do
  callMux h forceInline Selector.copySelector v C.null t

toCopyIntoApp :: Handle -> C.Value -> C.Value -> C.Comp -> IO C.Comp
toCopyIntoApp h source dest t = do
  toCopyIntoAppWith h False source dest t

toCopyIntoAppWith :: Handle -> C.ForceInline -> C.Value -> C.Value -> C.Comp -> IO C.Comp
toCopyIntoAppWith h forceInline source dest t = do
  callMux h forceInline Selector.copySelector source dest t

callMux :: Handle -> C.ForceInline -> Integer -> C.Value -> C.Value -> C.Comp -> IO C.Comp
callMux h forceInline selector arg extra t = do
  (muxVarName, muxVar) <- Gensym.createVar (gensymHandle h) "mux"
  let args = [Selector.selectorValue selector, arg, extra]
  return $ C.UpElim True muxVarName t (C.PiElimDownElim forceInline muxVar args)

bindLet :: [(Ident, C.Comp)] -> C.Comp -> C.Comp
bindLet =
  bindLetWithReducibility True

bindLetWithReducibility :: C.IsReducible -> [(Ident, C.Comp)] -> C.Comp -> C.Comp
bindLetWithReducibility isReducible binder cont =
  case binder of
    [] ->
      cont
    (x, e) : xes ->
      C.UpElim isReducible x e $ bindLetWithReducibility isReducible xes cont

makeMux ::
  Handle ->
  MuxSpec ->
  IO ([Ident], C.Comp)
makeMux h muxSpec = do
  let MuxSpec {discard, copy, size, defaultValues} = muxSpec
  let (argVarName, _) = arg muxSpec
  let (extraVarName, _) = extra muxSpec
  let (selectorVarName, selectorVar) = selector muxSpec
  let defaultCases = zipWith (\i v -> (EC.Int (Selector.defaultLabelSelector i), C.UpIntro v)) [0 ..] defaultValues
  let branchList = (EC.Int Selector.copySelector, copy) : (EC.Int Selector.sizeSelector, size) : defaultCases
  enumElim <- getEnumElim h [argVarName, extraVarName] selectorVar discard branchList
  return ([selectorVarName, argVarName, extraVarName], enumElim)

makeMuxStmt ::
  Handle ->
  O.Opacity ->
  DD.DefiniteDescription ->
  MuxSpec ->
  IO C.CompStmt
makeMuxStmt h opacity name muxSpec = do
  (params, e) <- makeMux h muxSpec
  return $ C.Def name opacity params e

data MuxSpec = MuxSpec
  { selector :: (Ident, C.Value),
    arg :: (Ident, C.Value),
    extra :: (Ident, C.Value),
    discard :: C.Comp,
    copy :: C.Comp,
    size :: C.Comp,
    defaultValues :: [C.Value]
  }

returnIntComp :: Integer -> C.Comp
returnIntComp value =
  C.UpIntro $ C.Int slotIntSize value

registerMux ::
  Handle ->
  O.Opacity ->
  DD.DefiniteDescription ->
  MuxSpec ->
  IO ()
registerMux h opacity name muxSpec = do
  (params, e) <- makeMux h muxSpec
  AuxEnv.insert (auxEnvHandle h) name (C.Def name opacity params e)

getEnumElim :: Handle -> [Ident] -> C.Value -> C.Comp -> [(EnumCase, C.Comp)] -> IO C.Comp
getEnumElim h idents d defaultBranch branchList = do
  case prune defaultBranch (nubOrdOn fst branchList) of
    Nothing ->
      return C.Unreachable
    Just (defaultBranch', branchList') -> do
      (newToOld, oldToNew) <- getSub (gensymHandle h) idents
      let sub = IntMap.fromList oldToNew
      defaultBranch'' <- Subst.subst (substHandle h) sub defaultBranch'
      let (tags, clauses) = unzip branchList'
      clauses' <- mapM (Subst.subst (substHandle h) sub) clauses
      return $ C.EnumElim newToOld d defaultBranch'' (zip tags clauses')

getSub :: Gensym.Handle -> [Ident] -> IO ([(Int, C.Value)], [(Int, C.Value)])
getSub h idents = do
  newIdents <- mapM (Gensym.newIdentFromIdent h) idents
  let newToOld = zip (map toInt newIdents) (map C.VarLocal idents)
  let oldToNew = zip (map toInt idents) (map C.VarLocal newIdents)
  return (newToOld, oldToNew)

prune :: C.Comp -> [(EnumCase, C.Comp)] -> Maybe (C.Comp, [(EnumCase, C.Comp)])
prune defaultBranch branchList = do
  let branchList' = filter (\(_, branch) -> not $ C.isUnreachable branch) branchList
  case (C.isUnreachable defaultBranch, branchList') of
    (False, _) ->
      Just (defaultBranch, branchList')
    (True, []) ->
      Nothing
    (True, (_, b) : rest) ->
      Just (b, rest)
