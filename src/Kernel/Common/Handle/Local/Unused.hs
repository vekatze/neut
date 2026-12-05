module Kernel.Common.Handle.Local.Unused
  ( Handle,
    new,
    insertGlobalLocator,
    insertImportAlias,
    insertRedundantImportAlias,
    insertRedundantGlobalLocator,
    insertPresetLocator,
    insertStaticFile,
    insertVariable,
    insertForeign,
    deleteGlobalLocator,
    deleteImportAlias,
    deleteStaticFile,
    deleteVariable,
    deleteForeign,
    getGlobalLocator,
    getImportAliases,
    getRedundantImportAliases,
    getRedundantGlobalLocators,
    getPresetLocators,
    getStaticFile,
    getVariable,
    getForeign,
    getUnusedImports,
  )
where

import Control.Monad
import Data.HashMap.Strict qualified as Map
import Data.HashSet qualified as HS
import Data.IORef
import Data.IntMap qualified as IntMap
import Data.Text qualified as T
import Kernel.Common.VarDefKind
import Language.Common.BaseName qualified as BN
import Language.Common.ExternalName qualified as EN
import Language.Common.Ident
import Language.Common.Ident.Reify
import Language.Common.UnusedGlobalLocators (UnusedGlobalLocators)
import Language.Common.UnusedImportAliases
import Logger.Hint
import Prelude hiding (lookup, read)

data Handle = Handle
  { unusedGlobalLocatorMapRef :: IORef (Map.HashMap T.Text [(Hint, T.Text)]), -- (SGL ~> [(hint, locatorText)])
    unusedImportAliasMapRef :: IORef (Map.HashMap BN.BaseName Hint),
    redundantImportAliasMapRef :: IORef (Map.HashMap BN.BaseName Hint),
    redundantGlobalLocatorListRef :: IORef [(T.Text, Hint)],
    presetLocatorSetRef :: IORef (HS.HashSet T.Text),
    unusedStaticFileMapRef :: IORef (Map.HashMap T.Text Hint),
    unusedVariableMapRef :: IORef (IntMap.IntMap (Hint, Ident, VarDefKind)),
    unusedForeignMapRef :: IORef (Map.HashMap EN.ExternalName Hint)
  }

new :: IO Handle
new = do
  unusedGlobalLocatorMapRef <- newIORef Map.empty
  unusedImportAliasMapRef <- newIORef Map.empty
  redundantImportAliasMapRef <- newIORef Map.empty
  redundantGlobalLocatorListRef <- newIORef []
  presetLocatorSetRef <- newIORef HS.empty
  unusedStaticFileMapRef <- newIORef Map.empty
  unusedVariableMapRef <- newIORef IntMap.empty
  unusedForeignMapRef <- newIORef Map.empty
  return $ Handle {..}

insertGlobalLocator :: Handle -> T.Text -> Hint -> T.Text -> IO ()
insertGlobalLocator h sglText m locatorText =
  modifyIORef' (unusedGlobalLocatorMapRef h) $ Map.insertWith (++) sglText [(m, locatorText)]

insertImportAlias :: Handle -> BN.BaseName -> Hint -> IO ()
insertImportAlias h importAlias m =
  modifyIORef' (unusedImportAliasMapRef h) $ Map.insert importAlias m

insertRedundantImportAlias :: Handle -> BN.BaseName -> Hint -> IO ()
insertRedundantImportAlias h importAlias m =
  modifyIORef' (redundantImportAliasMapRef h) $ Map.insert importAlias m

insertRedundantGlobalLocator :: Handle -> T.Text -> Hint -> IO ()
insertRedundantGlobalLocator h locatorText m =
  modifyIORef' (redundantGlobalLocatorListRef h) ((locatorText, m) :)

insertPresetLocator :: Handle -> T.Text -> IO ()
insertPresetLocator h locatorText =
  modifyIORef' (presetLocatorSetRef h) $ HS.insert locatorText

insertStaticFile :: Handle -> T.Text -> Hint -> IO ()
insertStaticFile h key m =
  modifyIORef' (unusedStaticFileMapRef h) $ Map.insert key m

insertVariable :: Handle -> Hint -> Ident -> VarDefKind -> IO ()
insertVariable h m x k =
  modifyIORef' (unusedVariableMapRef h) $ IntMap.insert (toInt x) (m, x, k)

insertForeign :: Handle -> EN.ExternalName -> Hint -> IO ()
insertForeign h name m =
  modifyIORef' (unusedForeignMapRef h) $ Map.insert name m

deleteGlobalLocator :: Handle -> T.Text -> IO ()
deleteGlobalLocator h sglText =
  modifyIORef' (unusedGlobalLocatorMapRef h) $ Map.delete sglText

deleteImportAlias :: Handle -> BN.BaseName -> IO ()
deleteImportAlias h importAlias =
  modifyIORef' (unusedImportAliasMapRef h) $ Map.delete importAlias

deleteStaticFile :: Handle -> T.Text -> IO ()
deleteStaticFile h key =
  modifyIORef' (unusedStaticFileMapRef h) $ Map.delete key

deleteVariable :: Handle -> Ident -> IO ()
deleteVariable h x = do
  modifyIORef' (unusedVariableMapRef h) $ IntMap.delete (toInt x)

deleteForeign :: Handle -> EN.ExternalName -> IO ()
deleteForeign h name =
  modifyIORef' (unusedForeignMapRef h) $ Map.delete name

getGlobalLocator :: Handle -> IO UnusedGlobalLocators
getGlobalLocator h = do
  uenv <- readIORef (unusedGlobalLocatorMapRef h)
  return $ Map.toList uenv

getImportAliases :: Handle -> IO UnusedImportAliases
getImportAliases h = do
  uenv <- readIORef (unusedImportAliasMapRef h)
  return $ Map.toList uenv

getRedundantImportAliases :: Handle -> IO [(BN.BaseName, Hint)]
getRedundantImportAliases h = do
  uenv <- readIORef (redundantImportAliasMapRef h)
  return $ Map.toList uenv

getRedundantGlobalLocators :: Handle -> IO [(T.Text, Hint)]
getRedundantGlobalLocators h =
  reverse <$> readIORef (redundantGlobalLocatorListRef h)

getPresetLocators :: Handle -> IO [T.Text]
getPresetLocators h =
  HS.toList <$> readIORef (presetLocatorSetRef h)

getStaticFile :: Handle -> IO [(T.Text, Hint)]
getStaticFile h = do
  uenv <- readIORef (unusedStaticFileMapRef h)
  return $ Map.toList uenv

getVariable :: Handle -> IO [(Hint, Ident, VarDefKind)]
getVariable h = do
  vars <- readIORef (unusedVariableMapRef h)
  return $ filter (\(_, var, _) -> not (isAnonymous var)) $ IntMap.elems vars

getForeign :: Handle -> IO [(EN.ExternalName, Hint)]
getForeign h = do
  uenv <- readIORef (unusedForeignMapRef h)
  return $ Map.toList uenv

getUnusedImports :: Handle -> IO (UnusedGlobalLocators, UnusedImportAliases)
getUnusedImports h = do
  unusedGlobalLocators <- getGlobalLocator h
  unusedImportAliases <- getImportAliases h
  return (unusedGlobalLocators, unusedImportAliases)
