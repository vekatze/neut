module Kernel.Clarify.Internal.Sigma
  ( Handle (..),
    DataConstructorInfo (..),
    FieldLayout (..),
    new,
    makeImmediateS4,
    makeClosureS4,
    immediateS4,
    closureS4,
    returnImmediateS4,
    returnClosureS4,
    closureEnvS4,
    returnSigmaDataS4,
    returnSigmaEnumS4,
    introCell,
    bindFieldsInPlace,
    materializeInlineField,
  )
where

import Control.Monad
import Control.Monad.IO.Class (MonadIO (liftIO))
import Data.IntMap qualified as IntMap
import Data.Maybe (mapMaybe)
import Gensym.Handle qualified as Gensym
import Kernel.Clarify.Internal.Linearize qualified as Linearize
import Kernel.Clarify.Internal.Utility (ResourceSpec (..))
import Kernel.Clarify.Internal.Utility qualified as Utility
import Language.Common.Arity qualified as Arity
import Language.Common.BaseLowType qualified as BLT
import Language.Common.CellLayout qualified as CL
import Language.Common.CreateSymbol qualified as Gensym
import Language.Common.DataInfo qualified as DI
import Language.Common.DataSize qualified as DS
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.Discriminant qualified as D
import Language.Common.ForeignCodType qualified as FCT
import Language.Common.Ident
import Language.Common.Ident.Reify (toInt)
import Language.Common.LowMagic qualified as LM
import Language.Common.Opacity qualified as O
import Language.Comp.Comp qualified as C
import Language.Comp.CreateVar qualified as Gensym
import Language.Comp.EnumCase qualified as EC
import Language.Comp.Subst qualified as Subst
import Language.Comp.Switcher qualified as Switcher

data Handle = Handle
  { gensymHandle :: Gensym.Handle,
    linearizeHandle :: Linearize.Handle,
    utilityHandle :: Utility.Handle,
    dataSize :: DS.DataSize
  }

data DataConstructorInfo = DataConstructorInfo
  { discriminant :: D.Discriminant,
    typeParams :: [(Ident, C.Comp)],
    consParams :: [(Ident, FieldLayout)],
    cellLayout :: CL.CellLayout
  }

data FieldLayout = FieldLayout
  { fieldType :: C.Comp,
    fieldShape :: CL.FieldStorage
  }

new :: Gensym.Handle -> Linearize.Handle -> Utility.Handle -> DS.DataSize -> Handle
new gensymHandle linearizeHandle utilityHandle dataSize = do
  Handle {..}

globalPointer :: DD.DefiniteDescription -> Arity.Arity -> C.Value
globalPointer name arity =
  C.VarGlobal name arity (FCT.Cod BLT.Pointer)

makeImmediateS4 :: Handle -> IO C.CompStmt
makeImmediateS4 h = do
  switch <- Gensym.createVar (gensymHandle h) "switch"
  arg@(_, argVar) <- Gensym.createVar (gensymHandle h) "arg"
  extra <- Gensym.createVar (gensymHandle h) "extra"
  let discard = C.UpIntro C.null
  let copy = C.UpIntro argVar
  Utility.makeSwitcherStmt (utilityHandle h) O.Transparent DD.imm $
    ResourceSpec
      { switch,
        arg,
        extra,
        discard,
        copy,
        size = Utility.returnIntComp Switcher.directSize,
        defaultValues = []
      }

makeClosureS4 :: Handle -> IO C.CompStmt
makeClosureS4 h = do
  (env, envVar) <- Gensym.createVar (gensymHandle h) "env"
  hole1 <- Gensym.newIdentFromText (gensymHandle h) "unused-sigarg"
  hole2 <- Gensym.newIdentFromText (gensymHandle h) "unused-sigarg"
  let xts = [(env, returnImmediateS4), (hole1, C.UpIntro envVar), (hole2, returnImmediateS4)]
  resourceSpec <- makeResourceSpecWithLayout h (DI.closureLayout (dataSize h)) xts
  Utility.makeSwitcherStmt (utilityHandle h) O.Transparent DD.cls resourceSpec

returnImmediateS4 :: C.Comp
returnImmediateS4 =
  C.UpIntro immediateS4

returnClosureS4 :: C.Comp
returnClosureS4 = do
  C.UpIntro $ globalPointer DD.cls Arity.arityS4

immediateS4 :: C.Value
immediateS4 =
  globalPointer DD.imm Arity.arityS4

closureS4 :: C.Value
closureS4 =
  globalPointer DD.cls Arity.arityS4

makeResourceSpecWithLayout :: Handle -> CL.CellLayout -> [(Ident, C.Comp)] -> IO ResourceSpec
makeResourceSpecWithLayout h layout xts = do
  switch <- Gensym.createVar (gensymHandle h) "switch"
  arg@(_, argVar) <- Gensym.createVar (gensymHandle h) "arg"
  extra@(_, extraVar) <- Gensym.createVar (gensymHandle h) "extra"
  discard <- sigmaT h layout xts argVar extraVar
  copy <- sigma4 h layout xts argVar extraVar
  let size = Utility.returnIntComp (toInteger $ CL.cellByteSize layout)
  return $ ResourceSpec {switch, arg, extra, discard, copy, size, defaultValues = []}

-- sigmaT [(x1, t1), ..., (xn, tn)] arg shouldRelease   ~>
--   let-without-free (x1, ..., xn) = arg;
--   <linearize x1, ..., xn>;
--   if shouldRelease == 1 { free arg };  -- free the outer storage only when requested
--   bind _ = t1 @ (0, x1, 1);           -- drop each field (owned drop)
--   ...
--   tn @ (0, xn, 1)                     -- the last drop is a tail call
sigmaT ::
  Handle ->
  CL.CellLayout ->
  [(Ident, C.Comp)] ->
  C.Value ->
  C.Value ->
  IO C.Comp
sigmaT h layout xts argVar shouldRelease = do
  unitList <- forM xts $ \(x, t) -> do
    Utility.toAffineApp (utilityHandle h) (C.VarLocal x) t
  body <- releaseThenDrop h shouldRelease argVar layout unitList
  body' <- Linearize.linearize (linearizeHandle h) xts body
  return $ C.SigmaElim False 0 layout (map fst xts) argVar body'

-- sigma4 [(x1, t1), ..., (xn, tn)] arg dest   ~>
--   bind target = (dest == null) ? malloc(n words) : dest;
--   let-without-free (x1, ..., xn) = arg;
--   <linearize x1, ..., xn>;
--   bind _ = store (t1 @ (1, x1, null)) into target[0];    -- owned-copy each field, store into slot
--   ...
--   bind _ = store (tn @ (1, xn, null)) into target[n-1];
--   return target     -- owned: the freshly-allocated target; placed: the given dest (ignored by caller)
sigma4 :: Handle -> CL.CellLayout -> [(Ident, C.Comp)] -> C.Value -> C.Value -> IO C.Comp
sigma4 h layout xts argVar dest = do
  copyWithDestination h layout dest $ \target -> do
    copyEntries <- copyFieldsInto h target layout 0 (directEntries layout xts)
    holes <- mapM (const $ Gensym.newIdentFromText (gensymHandle h) "_") copyEntries
    let bodyBase = Utility.bindLet (zip holes copyEntries) $ C.UpIntro C.null
    body' <- Linearize.linearize (linearizeHandle h) xts bodyBase
    return $ C.SigmaElim False 0 layout (map fst xts) argVar body'

releaseThenDrop :: Handle -> C.Value -> C.Value -> CL.CellLayout -> [C.Comp] -> IO C.Comp
releaseThenDrop h shouldRelease v layout drops = do
  releaseHole <- Gensym.newIdentFromText (gensymHandle h) "_"
  holes <- mapM (const $ Gensym.newIdentFromText (gensymHandle h) "arg") drops
  let release = freeOuterStorageIfRequested shouldRelease v layout (C.UpIntro C.null)
  return $ C.UpElim True releaseHole release $ sequenceDrops (zip holes drops)

sequenceDrops :: [(Ident, C.Comp)] -> C.Comp
sequenceDrops drops =
  case drops of
    [] ->
      C.UpIntro C.null
    [(_, lastDrop)] ->
      lastDrop
    (hole, drop') : rest ->
      C.UpElim True hole drop' $ sequenceDrops rest

freeOuterStorageIfRequested :: C.Value -> C.Value -> CL.CellLayout -> C.Comp -> C.Comp
freeOuterStorageIfRequested shouldRelease value layout cont = do
  let byteSize = CL.cellByteSize layout
  if byteSize == 0
    then cont
    else C.EnumElim [] shouldRelease (C.Free value (Just byteSize) cont) [(EC.Int 0, cont)]

selectCopyDestination :: Handle -> CL.CellLayout -> C.Value -> IO C.Comp
selectCopyDestination h layout dest = do
  let byteSize = CL.cellByteSize layout
  if byteSize == 0
    then return $ C.UpIntro C.null
    else do
      (sizeName, sizeVar) <- Gensym.createVar (gensymHandle h) "size"
      let size = Utility.returnIntComp (toInteger byteSize)
      let alloc = C.UpElim True sizeName size $ C.Primitive $ C.Alloc sizeVar
      return $ C.EnumElim [] dest (C.UpIntro dest) [(EC.Int 0, alloc)]

copyWithDestination :: Handle -> CL.CellLayout -> C.Value -> (C.Value -> IO C.Comp) -> IO C.Comp
copyWithDestination h layout dest fill = do
  targetName <- Gensym.newIdentFromText (gensymHandle h) "copy-dest"
  ignoredName <- Gensym.newIdentFromText (gensymHandle h) "_"
  target <- selectCopyDestination h layout dest
  fillTarget <- fill (C.VarLocal targetName)
  return $
    C.UpElim True targetName target $
      C.UpElim True ignoredName fillTarget $
        C.UpIntro (C.VarLocal targetName)

fieldAddress :: C.Value -> CL.CellLayout -> Int -> C.Comp
fieldAddress base layout slotIndex = do
  let (offset, _) = CL.cellSlots layout !! slotIndex
  C.Primitive $ C.ShiftPointer base (toInteger offset)

directEntries :: CL.CellLayout -> [(Ident, C.Comp)] -> [(Ident, FieldLayout)]
directEntries layout entries =
  zipWith (\(x, t) (_, width) -> (x, FieldLayout t (CL.StoredDirect width))) entries (CL.cellSlots layout)

copyDirectValueIntoField ::
  Handle ->
  C.Value ->
  CL.CellLayout ->
  Int ->
  CL.FieldWidth ->
  Ident ->
  C.Comp ->
  IO C.Comp
copyDirectValueIntoField h dest layout slotIndex width x t = do
  destSlotName <- Gensym.newIdentFromText (gensymHandle h) "dest-slot"
  copiedName <- Gensym.newIdentFromText (gensymHandle h) "copied"
  storeName <- Gensym.newIdentFromText (gensymHandle h) "_"
  copy <- Utility.toRelevantApp (utilityHandle h) (C.VarLocal x) t
  let destSlot = fieldAddress dest layout slotIndex
  let lowType = CL.widthBaseLowType width
  let store = C.Primitive $ C.Magic $ LM.Store lowType C.null (C.VarLocal copiedName) (C.VarLocal destSlotName)
  return $
    C.UpElim True destSlotName destSlot $
      C.UpElim True copiedName copy $
        C.UpElim True storeName store $
          C.UpIntro C.null

closureEnvS4 ::
  Handle ->
  DD.DefiniteDescription ->
  CL.CellLayout ->
  [(Ident, C.Comp)] ->
  [C.Value] ->
  IO C.Value
closureEnvS4 h closureName layout mxts defaultValues =
  case mxts of
    []
      | null defaultValues ->
          return immediateS4 -- performance optimization; not necessary for correctness
    _ -> do
      let name = DD.getClosureEnvDD closureName
      resourceSpec <- makeResourceSpecWithLayout h layout mxts
      let resourceSpec' = resourceSpec {defaultValues}
      liftIO $ Utility.registerSwitcher (utilityHandle h) O.Transparent name resourceSpec'
      return $ globalPointer name Arity.arityS4

returnSigmaDataS4 ::
  Handle ->
  DD.DefiniteDescription ->
  O.Opacity ->
  DI.CellShape ->
  [DataConstructorInfo] ->
  IO C.Comp
returnSigmaDataS4 h dataName opacity shape dataInfo = do
  switch <- Gensym.createVar (gensymHandle h) "switch"
  arg@(_, argVar) <- Gensym.createVar (gensymHandle h) "arg"
  extra@(_, extraVar) <- Gensym.createVar (gensymHandle h) "extra"
  discard <- sigmaDataT h shape dataInfo argVar extraVar
  copy <- sigmaData4 h shape dataInfo argVar extraVar
  let dataName' = DD.getFormDD dataName
  Utility.registerSwitcher (utilityHandle h) opacity dataName' $ do
    let size = Utility.returnIntComp (toInteger $ DI.shapeByteSize shape)
    ResourceSpec {switch, arg, extra, discard, copy, size, defaultValues = []}
  return $ C.UpIntro $ globalPointer dataName' Arity.arityS4

returnSigmaEnumS4 ::
  Handle ->
  DD.DefiniteDescription ->
  O.Opacity ->
  IO C.Comp
returnSigmaEnumS4 h dataName opacity = do
  switch <- Gensym.createVar (gensymHandle h) "switch"
  arg@(_, argVar) <- Gensym.createVar (gensymHandle h) "arg"
  extra <- Gensym.createVar (gensymHandle h) "extra"
  let discard = C.UpIntro C.null
  let copy = C.UpIntro argVar
  let dataName' = DD.getFormDD dataName
  Utility.registerSwitcher (utilityHandle h) opacity dataName' $
    ResourceSpec
      { switch,
        arg,
        extra,
        discard,
        copy,
        size = Utility.returnIntComp Switcher.directSize,
        defaultValues = []
      }
  return $ C.UpIntro $ globalPointer dataName' Arity.arityS4

sigmaData ::
  Handle ->
  DI.CellShape ->
  (DataConstructorInfo -> C.Value -> IO C.Comp) ->
  [DataConstructorInfo] ->
  C.Value ->
  IO C.Comp
sigmaData h shape resourceHandler dataInfo arg = do
  case dataInfo of
    [] ->
      return $ C.UpIntro arg
    [info] -> do
      localName <- Gensym.newIdentFromText (gensymHandle h) "local"
      body <- resourceHandler info (C.VarLocal localName)
      return $ C.UpElim False localName (C.UpIntro arg) body
    _ -> do
      let discList' = map (discriminantToEnumCase . discriminant) dataInfo
      localName <- Gensym.newIdentFromText (gensymHandle h) "local"
      binderList' <- mapM (\info -> resourceHandler info (C.VarLocal localName)) dataInfo
      (disc, discVar) <- Gensym.createVar (gensymHandle h) "disc"
      let branchList = zip discList' (init binderList')
      enumElim <- Utility.getEnumElim (utilityHandle h) [localName] discVar (last binderList') branchList
      let loadDiscriminant = C.Primitive (C.Magic (LM.Load (DI.discriminantLoadType shape) (C.VarLocal localName)))
      return $
        C.UpElim False localName (C.UpIntro arg) $
          C.UpElim True disc loadDiscriminant enumElim

sigmaDataT :: Handle -> DI.CellShape -> [DataConstructorInfo] -> C.Value -> C.Value -> IO C.Comp
sigmaDataT h shape dataInfo arg shouldRelease = do
  sigmaData h shape (\info -> sigmaBinderT h shape info shouldRelease) dataInfo arg

sigmaData4 :: Handle -> DI.CellShape -> [DataConstructorInfo] -> C.Value -> C.Value -> IO C.Comp
sigmaData4 h shape dataInfo arg dest = do
  case dataInfo of
    [] ->
      return $ C.UpIntro arg
    info : _ -> do
      copyWithDestination h (cellLayout info) dest $ \target -> do
        sigmaData h shape (\info' -> sigmaBinder4 h shape info' target) dataInfo arg

-- discarder of one data constructor (layout: [disc | a1..ak | field1..fieldm]).
-- sigmaBinderT info shouldRelease v   ~>
--   let-without-free (disc, a1..ak, <field slots>) = v;
--   <linearize ...>;
--   bind _ = disc @ (0, _, 1);                -- owned-drop the header
--   bind _ = a_i @ (0, _, 1);                 -- owned-drop the type args
--   bind _ = <drop inline field_j in place>;
--   if shouldRelease == 1 { free v };         -- free the outer storage only when requested
--   bind _ = <drop direct field_k>;
--   ...
--   <drop the last direct field>              -- a tail call
sigmaBinderT :: Handle -> DI.CellShape -> DataConstructorInfo -> C.Value -> C.Value -> IO C.Comp
sigmaBinderT h shape info shouldRelease v = do
  headerEntries <- makeHeaderEntries h shape
  let typeArgEntries = typeParams info
  let fields = consParams info
  let readEntries = headerEntries ++ typeArgEntries
  readApps <- forM readEntries $ \(x, t) -> do
    Utility.toAffineApp (utilityHandle h) (C.VarLocal x) t
  let inlineFields = [(x, field) | (x, field@FieldLayout {fieldShape = CL.StoredFlat _}) <- fields]
  let directFields = [(x, field) | (x, field@FieldLayout {fieldShape = CL.StoredDirect _}) <- fields]
  inlineDrops <- forM inlineFields $ \(x, field) -> do
    Utility.toDropInPlaceAppWith (utilityHandle h) True (C.VarLocal x) (fieldType field)
  directDrops <- forM directFields $ \(x, field) -> do
    Utility.toAffineApp (utilityHandle h) (C.VarLocal x) (fieldType field)
  let as = readApps ++ inlineDrops
  holes <- mapM (const $ Gensym.newIdentFromText (gensymHandle h) "arg") as
  afterRelease <- releaseThenDrop h shouldRelease v (cellLayout info) directDrops
  let bodyBase = Utility.bindLet (zip holes as) afterRelease
  let fieldStart = length headerEntries + length typeArgEntries
  bodyWithFields <- bindFieldsInPlace h v (cellLayout info) fieldStart (map (fmap fieldShape) fields) bodyBase
  body' <- Linearize.linearize (linearizeHandle h) readEntries bodyWithFields
  return $ C.SigmaElim False 0 (cellLayout info) (map fst readEntries) v body'

-- copier of one data constructor into dest (layout: [disc | a1..ak | field1..fieldm]).
-- sigmaBinder4 info dest v   ~>
--   let-without-free (disc, a1..ak, <field slots>) = v;
--   <linearize ...>;
--   bind _ = store (disc @ (1, _, null)) into dest[slot];   -- owned-copy the header, store into slot
--   bind _ = store (a_i @ (1, _, null)) into dest[slot];    -- owned-copy the type args, store into slot
--   bind _ = <copy field_j into dest>;
--   return ()
sigmaBinder4 :: Handle -> DI.CellShape -> DataConstructorInfo -> C.Value -> C.Value -> IO C.Comp
sigmaBinder4 h shape info dest v = do
  headerEntries <- makeHeaderEntries h shape
  let n = length headerEntries
  let typeArgEntries = typeParams info
  let fields = consParams info
  let readEntries = headerEntries ++ typeArgEntries
  readCopies <- copyFieldsInto h dest (cellLayout info) 0 (directEntries (cellLayout info) readEntries)
  fieldCopies <- copyFieldsInto h dest (cellLayout info) (n + length typeArgEntries) fields
  holes <- mapM (const $ Gensym.newIdentFromText (gensymHandle h) "_") (readCopies ++ fieldCopies)
  let bodyBase = Utility.bindLet (zip holes (readCopies ++ fieldCopies)) $ C.UpIntro C.null
  bodyWithFields <- bindFieldsInPlace h v (cellLayout info) (n + length typeArgEntries) (map (fmap fieldShape) fields) bodyBase
  body' <- Linearize.linearize (linearizeHandle h) readEntries bodyWithFields
  return $ C.SigmaElim False 0 (cellLayout info) (map fst headerEntries ++ map fst (typeParams info)) v body'

makeHeaderEntries :: Handle -> DI.CellShape -> IO [(Ident, C.Comp)]
makeHeaderEntries h shape =
  case DI.shapeHeader shape of
    Nothing ->
      return []
    Just _ -> do
      disc <- Gensym.newIdentFromText (gensymHandle h) "unused-sigarg"
      return [(disc, returnImmediateS4)]

copyFieldsInto :: Handle -> C.Value -> CL.CellLayout -> Int -> [(Ident, FieldLayout)] -> IO [C.Comp]
copyFieldsInto h dest layout slotIndex fields = do
  case fields of
    [] ->
      return []
    (x, field) : rest -> do
      copy <- copyFieldInto h dest layout slotIndex x field
      rest' <- copyFieldsInto h dest layout (slotIndex + CL.storageSlotCount (fieldShape field)) rest
      return $ copy : rest'

copyFieldInto :: Handle -> C.Value -> CL.CellLayout -> Int -> Ident -> FieldLayout -> IO C.Comp
copyFieldInto h dest layout slotIndex x field =
  case fieldShape field of
    CL.StoredDirect width ->
      copyDirectValueIntoField h dest layout slotIndex width x (fieldType field)
    CL.StoredFlat _ -> do
      destSlotName <- Gensym.newIdentFromText (gensymHandle h) "dest-slot"
      let destSlot = fieldAddress dest layout slotIndex
      placedCopy <-
        Utility.toCopyIntoApp (utilityHandle h) (C.VarLocal x) (C.VarLocal destSlotName) (fieldType field)
      return $ C.UpElim True destSlotName destSlot placedCopy

data ChunkUnpack = ChunkUnpack CL.Chunks [Ident] C.Value

introCell :: Handle -> CL.CellLayout -> [(CL.FieldStorage, C.Value)] -> IO C.Comp
introCell h layout entries = do
  expansions <- mapM (expandCellEntry h) entries
  let values = concatMap fst expansions
  let unpacks = mapMaybe snd expansions
  return $ foldr unpackChunks (C.UpIntro (C.SigmaIntro layout values)) unpacks

expandCellEntry :: Handle -> (CL.FieldStorage, C.Value) -> IO ([C.Value], Maybe ChunkUnpack)
expandCellEntry h (storage, value) =
  case storage of
    CL.StoredDirect _ ->
      return ([value], Nothing)
    CL.StoredFlat chunks -> do
      chunkNames <- mapM (const $ Gensym.newIdentFromText (gensymHandle h) "chunk") chunks
      return (map C.VarLocal chunkNames, Just (ChunkUnpack chunks chunkNames value))

unpackChunks :: ChunkUnpack -> C.Comp -> C.Comp
unpackChunks (ChunkUnpack chunks chunkNames value) body =
  C.SigmaElim True 0 (CL.chunkCell chunks) chunkNames value body

bindFieldsInPlace :: Handle -> C.Value -> CL.CellLayout -> Int -> [(Ident, CL.FieldStorage)] -> C.Comp -> IO C.Comp
bindFieldsInPlace h v layout slotIndex fields body =
  case fields of
    [] ->
      return body
    (x, field) : rest -> do
      rest' <- bindFieldsInPlace h v layout (slotIndex + CL.storageSlotCount field) rest body
      case field of
        CL.StoredDirect _ ->
          return $ C.SigmaElim False slotIndex layout [x] v rest'
        CL.StoredFlat _ ->
          return $ C.UpElim True x (fieldAddress v layout slotIndex) rest'

materializeInlineField :: Handle -> Ident -> CL.Chunks -> C.Comp -> IO C.Comp
materializeInlineField h x chunks body = do
  slots <- mapM (const $ Gensym.newIdentFromText (gensymHandle h) "field") chunks
  cell <- Gensym.newIdentFromIdent (gensymHandle h) x
  body' <- Subst.subst (Subst.new (gensymHandle h)) (IntMap.singleton (toInt x) (C.VarLocal cell)) body
  let cellLayout = CL.chunkCell chunks
  return $
    C.SigmaElim False 0 cellLayout slots (C.VarLocal x) $
      C.UpElim False cell (C.UpIntro (C.SigmaIntro cellLayout (map C.VarLocal slots))) body'

discriminantToEnumCase :: D.Discriminant -> EC.EnumCase
discriminantToEnumCase discriminant =
  EC.Int (D.reify discriminant)
