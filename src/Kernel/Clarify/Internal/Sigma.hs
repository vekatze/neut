module Kernel.Clarify.Internal.Sigma
  ( Handle (..),
    DataConstructorInfo (..),
    FieldLayout (..),
    new,
    makeImmediateMux,
    makeClosureMux,
    immediateMux,
    closureMux,
    returnImmediateMux,
    returnClosureMux,
    closureEnvMux,
    returnSigmaDataMux,
    returnSigmaEnumMux,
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
import Kernel.Clarify.Internal.Utility (MuxSpec (..))
import Kernel.Clarify.Internal.Utility qualified as Utility
import Language.Common.Arity qualified as Arity
import Language.Common.CellLayout qualified as CL
import Language.Common.CreateSymbol qualified as Gensym
import Language.Common.DataInfo qualified as DI
import Language.Common.DataSize qualified as DS
import Language.Common.DefiniteDescription qualified as DD
import Language.Common.Discriminant qualified as D
import Language.Common.Ident
import Language.Common.Ident.Reify (toInt)
import Language.Common.LowMagic qualified as LM
import Language.Common.Opacity qualified as O
import Language.Comp.Comp qualified as C
import Language.Comp.CreateVar qualified as Gensym
import Language.Comp.EnumCase qualified as EC
import Language.Comp.Selector qualified as Selector
import Language.Comp.Subst qualified as Subst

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
  C.VarGlobal name arity

makeImmediateMux :: Handle -> IO C.CompStmt
makeImmediateMux h = do
  selector <- Gensym.newIdentFromText (gensymHandle h) "selector"
  (arg, argVar) <- Gensym.createVar (gensymHandle h) "arg"
  extra <- Gensym.newIdentFromText (gensymHandle h) "extra"
  let discard = C.UpIntro C.null
  let copy = C.UpIntro argVar
  Utility.makeMuxStmt (utilityHandle h) O.Transparent DD.imm $
    MuxSpec
      { selector,
        arg,
        extra,
        discard,
        copy,
        size = Utility.returnIntComp Selector.directSize,
        defaultValues = []
      }

makeClosureMux :: Handle -> IO C.CompStmt
makeClosureMux h = do
  (env, envVar) <- Gensym.createVar (gensymHandle h) "env"
  hole1 <- Gensym.newIdentFromText (gensymHandle h) "unused-sigarg"
  hole2 <- Gensym.newIdentFromText (gensymHandle h) "unused-sigarg"
  let xts = [(env, returnImmediateMux), (hole1, C.UpIntro envVar), (hole2, returnImmediateMux)]
  muxSpec <- makeMuxSpecWithLayout h (DI.closureLayout (dataSize h)) xts
  Utility.makeMuxStmt (utilityHandle h) O.Transparent DD.cls muxSpec

returnImmediateMux :: C.Comp
returnImmediateMux =
  C.UpIntro immediateMux

returnClosureMux :: C.Comp
returnClosureMux = do
  C.UpIntro $ globalPointer DD.cls Arity.muxArity

immediateMux :: C.Value
immediateMux =
  globalPointer DD.imm Arity.muxArity

closureMux :: C.Value
closureMux =
  globalPointer DD.cls Arity.muxArity

makeMuxSpecWithLayout :: Handle -> CL.CellLayout -> [(Ident, C.Comp)] -> IO MuxSpec
makeMuxSpecWithLayout h layout xts = do
  selector <- Gensym.newIdentFromText (gensymHandle h) "selector"
  (arg, argVar) <- Gensym.createVar (gensymHandle h) "arg"
  (extra, extraVar) <- Gensym.createVar (gensymHandle h) "extra"
  discard <- sigmaDiscard h layout xts argVar extraVar
  copy <- sigmaCopy h layout xts argVar extraVar
  let size = Utility.returnIntComp (toInteger $ CL.cellByteSize layout)
  return $ MuxSpec {selector, arg, extra, discard, copy, size, defaultValues = []}

-- sigmaDiscard [(x1, t1), ..., (xn, tn)] arg shouldRelease   ~>
--   let[release := shouldRelease] (x1, ..., xn) = arg;  -- free the outer storage only when requested
--   <linearize x1, ..., xn>;
--   bind _ = t1 @ (0, x1, 1);           -- discard each field (owned discard)
--   ...
--   tn @ (0, xn, 1)                     -- the last discard is a tail call
sigmaDiscard ::
  Handle ->
  CL.CellLayout ->
  [(Ident, C.Comp)] ->
  C.Value ->
  C.Value ->
  IO C.Comp
sigmaDiscard h layout xts argVar shouldRelease = do
  unitList <- forM xts $ \(x, t) -> do
    Utility.toDiscardApp (utilityHandle h) (C.VarLocal x) t
  holes <- mapM (const $ Gensym.newIdentFromText (gensymHandle h) "arg") unitList
  body <- Linearize.linearize (linearizeHandle h) (map Linearize.owned xts) $ sequenceDiscards (zip holes unitList)
  return $ C.SigmaElim shouldRelease 0 layout (map fst xts) argVar body

-- sigmaCopy [(x1, t1), ..., (xn, tn)] arg dest   ~>
--   bind target = (dest == null) ? malloc(n words) : dest;
--   let[release := 0] (x1, ..., xn) = arg;
--   bind _ = <linearize x1, ..., xn as borrowed variables> (store x1 into target[0]);
--   ...
--   bind _ = <linearize x1, ..., xn as borrowed variables> (store xn into target[n-1]);
--   return target
sigmaCopy :: Handle -> CL.CellLayout -> [(Ident, C.Comp)] -> C.Value -> C.Value -> IO C.Comp
sigmaCopy h layout xts argVar dest = do
  copyWithDestination h layout dest $ \target -> do
    stores <- storeEntriesInto h target layout (map fst xts)
    stores' <- mapM (Linearize.linearize (linearizeHandle h) (map Linearize.borrowed xts)) stores
    holes <- mapM (const $ Gensym.newIdentFromText (gensymHandle h) "_") stores'
    let body = Utility.bindLet (zip holes stores') $ C.UpIntro C.null
    return $ C.SigmaElim C.false 0 layout (map fst xts) argVar body

releaseThenDiscard :: Handle -> C.Value -> C.Value -> CL.CellLayout -> [C.Comp] -> IO C.Comp
releaseThenDiscard h shouldRelease v layout discards = do
  releaseHole <- Gensym.newIdentFromText (gensymHandle h) "_"
  holes <- mapM (const $ Gensym.newIdentFromText (gensymHandle h) "arg") discards
  let release = freeOuterStorageIfRequested shouldRelease v layout (C.UpIntro C.null)
  return $ C.UpElim releaseHole release $ sequenceDiscards (zip holes discards)

sequenceDiscards :: [(Ident, C.Comp)] -> C.Comp
sequenceDiscards discards =
  case discards of
    [] ->
      C.UpIntro C.null
    [(_, lastDiscard)] ->
      lastDiscard
    (hole, discard') : rest ->
      C.UpElim hole discard' $ sequenceDiscards rest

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
      let alloc = C.UpElim sizeName size $ C.Primitive $ C.Alloc sizeVar
      return $ C.EnumElim [] dest (C.UpIntro dest) [(EC.Int 0, alloc)]

copyWithDestination :: Handle -> CL.CellLayout -> C.Value -> (C.Value -> IO C.Comp) -> IO C.Comp
copyWithDestination h layout dest fill = do
  targetName <- Gensym.newIdentFromText (gensymHandle h) "copy-dest"
  ignoredName <- Gensym.newIdentFromText (gensymHandle h) "_"
  target <- selectCopyDestination h layout dest
  fillTarget <- fill (C.VarLocal targetName)
  return $
    C.UpElim targetName target $
      C.UpElim ignoredName fillTarget $
        C.UpIntro (C.VarLocal targetName)

fieldAddress :: C.Value -> CL.CellLayout -> Int -> C.Comp
fieldAddress base layout slotIndex = do
  let (offset, _) = CL.cellSlots layout !! slotIndex
  C.Primitive $ C.ShiftPointer base (toInteger offset)

storeEntriesInto :: Handle -> C.Value -> CL.CellLayout -> [Ident] -> IO [C.Comp]
storeEntriesInto h dest layout xs =
  forM (zip3 [0 ..] xs (CL.cellSlots layout)) $ \(slotIndex, x, (_, width)) ->
    storeDirectValueIntoField h dest layout slotIndex width (C.VarLocal x)

storeDirectValueIntoField ::
  Handle ->
  C.Value ->
  CL.CellLayout ->
  Int ->
  CL.FieldWidth ->
  C.Value ->
  IO C.Comp
storeDirectValueIntoField h dest layout slotIndex width value = do
  destSlotName <- Gensym.newIdentFromText (gensymHandle h) "dest-slot"
  storeName <- Gensym.newIdentFromText (gensymHandle h) "_"
  let destSlot = fieldAddress dest layout slotIndex
  let lowType = CL.widthBaseLowType width
  let store = C.Primitive $ C.Magic $ LM.Store lowType () value (C.VarLocal destSlotName)
  return $
    C.UpElim destSlotName destSlot $
      C.UpElim storeName store $
        C.UpIntro C.null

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
  copiedName <- Gensym.newIdentFromText (gensymHandle h) "copied"
  copy <- Utility.toCopyApp (utilityHandle h) (C.VarLocal x) t
  store <- storeDirectValueIntoField h dest layout slotIndex width (C.VarLocal copiedName)
  return $ C.UpElim copiedName copy store

closureEnvMux ::
  Handle ->
  DD.DefiniteDescription ->
  CL.CellLayout ->
  [(Ident, C.Comp)] ->
  [C.Value] ->
  IO C.Value
closureEnvMux h closureName layout mxts defaultValues =
  case mxts of
    []
      | null defaultValues ->
          return immediateMux -- performance optimization; not necessary for correctness
    _ -> do
      let name = DD.getClosureEnvDD closureName
      muxSpec <- makeMuxSpecWithLayout h layout mxts
      let muxSpec' = muxSpec {defaultValues}
      liftIO $ Utility.registerMux (utilityHandle h) O.Transparent name muxSpec'
      return $ globalPointer name Arity.muxArity

returnSigmaDataMux ::
  Handle ->
  DD.DefiniteDescription ->
  O.Opacity ->
  DI.CellShape ->
  [DataConstructorInfo] ->
  IO C.Comp
returnSigmaDataMux h dataName opacity shape dataInfo = do
  selector <- Gensym.newIdentFromText (gensymHandle h) "selector"
  (arg, argVar) <- Gensym.createVar (gensymHandle h) "arg"
  (extra, extraVar) <- Gensym.createVar (gensymHandle h) "extra"
  discard <- sigmaDataDiscard h shape dataInfo argVar extraVar
  copy <- sigmaDataCopy h shape dataInfo argVar extraVar
  let dataName' = DD.getFormDD dataName
  Utility.registerMux (utilityHandle h) opacity dataName' $ do
    let size = Utility.returnIntComp (toInteger $ DI.shapeByteSize shape)
    MuxSpec {selector, arg, extra, discard, copy, size, defaultValues = []}
  return $ C.UpIntro $ globalPointer dataName' Arity.muxArity

returnSigmaEnumMux ::
  Handle ->
  DD.DefiniteDescription ->
  O.Opacity ->
  IO C.Comp
returnSigmaEnumMux h dataName opacity = do
  selector <- Gensym.newIdentFromText (gensymHandle h) "selector"
  (arg, argVar) <- Gensym.createVar (gensymHandle h) "arg"
  extra <- Gensym.newIdentFromText (gensymHandle h) "extra"
  let discard = C.UpIntro C.null
  let copy = C.UpIntro argVar
  let dataName' = DD.getFormDD dataName
  Utility.registerMux (utilityHandle h) opacity dataName' $
    MuxSpec
      { selector,
        arg,
        extra,
        discard,
        copy,
        size = Utility.returnIntComp Selector.directSize,
        defaultValues = []
      }
  return $ C.UpIntro $ globalPointer dataName' Arity.muxArity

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
      return $ C.UpElim localName (C.Primitive $ C.Share arg) body
    _ -> do
      let discList' = map (discriminantToEnumCase . discriminant) dataInfo
      localName <- Gensym.newIdentFromText (gensymHandle h) "local"
      binderList' <- mapM (\info -> resourceHandler info (C.VarLocal localName)) dataInfo
      (disc, discVar) <- Gensym.createVar (gensymHandle h) "disc"
      let branchList = zip discList' (init binderList')
      enumElim <- Utility.getEnumElim (utilityHandle h) [localName] discVar (last binderList') branchList
      let loadDiscriminant = C.Primitive (C.Magic (LM.Load (DI.discriminantLoadType shape) (C.VarLocal localName)))
      return $
        C.UpElim localName (C.Primitive $ C.Share arg) $
          C.UpElim disc loadDiscriminant enumElim

sigmaDataDiscard :: Handle -> DI.CellShape -> [DataConstructorInfo] -> C.Value -> C.Value -> IO C.Comp
sigmaDataDiscard h shape dataInfo arg shouldRelease = do
  sigmaData h shape (\info -> sigmaBinderDiscard h shape info shouldRelease) dataInfo arg

sigmaDataCopy :: Handle -> DI.CellShape -> [DataConstructorInfo] -> C.Value -> C.Value -> IO C.Comp
sigmaDataCopy h shape dataInfo arg dest = do
  case dataInfo of
    [] ->
      return $ C.UpIntro arg
    info : _ -> do
      copyWithDestination h (cellLayout info) dest $ \target -> do
        sigmaData h shape (\info' -> sigmaBinderCopy h shape info' target) dataInfo arg

-- discarder of one data constructor (layout: [disc | a1..ak | field1..fieldm]).
-- sigmaBinderDiscard info shouldRelease v   ~>
--   let[release := 0] (disc, a1..ak, <field slots>) = v;
--   <linearize ...>;
--   bind _ = disc @ (0, _, 1);                -- owned-discard the header
--   bind _ = a_i @ (0, _, 1);                 -- owned-discard the type args
--   bind _ = <discard inline field_j in place>;
--   if shouldRelease == 1 { free v };         -- free the outer storage only when requested
--   bind _ = <discard direct field_k>;
--   ...
--   <discard the last direct field>              -- a tail call
sigmaBinderDiscard :: Handle -> DI.CellShape -> DataConstructorInfo -> C.Value -> C.Value -> IO C.Comp
sigmaBinderDiscard h shape info shouldRelease v = do
  headerEntries <- makeHeaderEntries h shape
  let typeArgEntries = typeParams info
  let fields = consParams info
  let readEntries = headerEntries ++ typeArgEntries
  readApps <- forM readEntries $ \(x, t) -> do
    Utility.toDiscardApp (utilityHandle h) (C.VarLocal x) t
  let inlineFields = [(x, field) | (x, field@FieldLayout {fieldShape = CL.StoredFlat _}) <- fields]
  let directFields = [(x, field) | (x, field@FieldLayout {fieldShape = CL.StoredDirect _}) <- fields]
  inlineDiscards <- forM inlineFields $ \(x, field) -> do
    Utility.toDiscardInPlaceAppWith (utilityHandle h) True (C.VarLocal x) (fieldType field)
  directDiscards <- forM directFields $ \(x, field) -> do
    Utility.toDiscardApp (utilityHandle h) (C.VarLocal x) (fieldType field)
  let as = readApps ++ inlineDiscards
  holes <- mapM (const $ Gensym.newIdentFromText (gensymHandle h) "arg") as
  afterRelease <- releaseThenDiscard h shouldRelease v (cellLayout info) directDiscards
  let bodyBase = Utility.bindLet (zip holes as) afterRelease
  let fieldStart = length headerEntries + length typeArgEntries
  bodyWithFields <- bindFieldsInPlace h v (cellLayout info) fieldStart (map (fmap fieldShape) fields) bodyBase
  body' <- Linearize.linearize (linearizeHandle h) (map Linearize.owned readEntries) bodyWithFields
  return $ C.SigmaElim C.false 0 (cellLayout info) (map fst readEntries) v body'

-- copier of one data constructor into dest (layout: [disc | a1..ak | field1..fieldm]).
-- sigmaBinderCopy info dest v   ~>
--   let[release := 0] (disc, a1..ak, <field slots>) = v;
--   bind _ = <linearize disc, a1..ak as borrowed variables> (store disc into dest[slot]);
--   bind _ = <linearize disc, a1..ak as borrowed variables> (store a_i into dest[slot]);
--   bind _ = <linearize disc, a1..ak as borrowed variables> (<copy field_j into dest>);
--   return ()
sigmaBinderCopy :: Handle -> DI.CellShape -> DataConstructorInfo -> C.Value -> C.Value -> IO C.Comp
sigmaBinderCopy h shape info dest v = do
  headerEntries <- makeHeaderEntries h shape
  let n = length headerEntries
  let typeArgEntries = typeParams info
  let fields = consParams info
  let readEntries = headerEntries ++ typeArgEntries
  readStores <- storeEntriesInto h dest (cellLayout info) (map fst readEntries)
  fieldCopies <- copyFieldsInto h dest (cellLayout info) (n + length typeArgEntries) fields
  let writes = readStores ++ fieldCopies
  writes' <- mapM (Linearize.linearize (linearizeHandle h) (map Linearize.borrowed readEntries)) writes
  holes <- mapM (const $ Gensym.newIdentFromText (gensymHandle h) "_") writes'
  let bodyBase = Utility.bindLet (zip holes writes') $ C.UpIntro C.null
  body <- bindFieldsInPlace h v (cellLayout info) (n + length typeArgEntries) (map (fmap fieldShape) fields) bodyBase
  return $ C.SigmaElim C.false 0 (cellLayout info) (map fst readEntries) v body

makeHeaderEntries :: Handle -> DI.CellShape -> IO [(Ident, C.Comp)]
makeHeaderEntries h shape =
  case DI.shapeHeader shape of
    Nothing ->
      return []
    Just _ -> do
      disc <- Gensym.newIdentFromText (gensymHandle h) "unused-sigarg"
      return [(disc, returnImmediateMux)]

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
      return $ C.UpElim destSlotName destSlot placedCopy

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
  C.SigmaElim C.true 0 (CL.chunkCell chunks) chunkNames value body

bindFieldsInPlace :: Handle -> C.Value -> CL.CellLayout -> Int -> [(Ident, CL.FieldStorage)] -> C.Comp -> IO C.Comp
bindFieldsInPlace h v layout slotIndex fields body =
  case fields of
    [] ->
      return body
    (x, field) : rest -> do
      rest' <- bindFieldsInPlace h v layout (slotIndex + CL.storageSlotCount field) rest body
      case field of
        CL.StoredDirect _ ->
          return $ C.SigmaElim C.false slotIndex layout [x] v rest'
        CL.StoredFlat _ ->
          return $ C.UpElim x (fieldAddress v layout slotIndex) rest'

materializeInlineField :: Handle -> Ident -> CL.Chunks -> C.Comp -> IO C.Comp
materializeInlineField h x chunks body = do
  slots <- mapM (const $ Gensym.newIdentFromText (gensymHandle h) "field") chunks
  cell <- Gensym.newIdentFromIdent (gensymHandle h) x
  body' <- Subst.subst (Subst.new (gensymHandle h)) (IntMap.singleton (toInt x) (C.VarLocal cell)) body
  let cellLayout = CL.chunkCell chunks
  return $
    C.SigmaElim C.false 0 cellLayout slots (C.VarLocal x) $
      C.UpElim cell (C.Primitive $ C.Share $ C.SigmaIntro cellLayout $ map C.VarLocal slots) body'

discriminantToEnumCase :: D.Discriminant -> EC.EnumCase
discriminantToEnumCase discriminant =
  EC.Int (D.reify discriminant)
