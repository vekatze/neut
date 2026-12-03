module Kernel.Elaborate.Internal.TypeMessage
  ( describeTypeVars,
    showTypeInMessage,
  )
where

import Control.Monad (forM)
import Data.Maybe (catMaybes)
import Data.Text qualified as T
import Kernel.Common.Handle.Global.Env qualified as Env
import Kernel.Common.Module qualified as Module
import Kernel.Elaborate.Internal.Handle.Elaborate
import Kernel.Elaborate.Internal.Handle.WeakType qualified as WeakType
import Language.Common.DefiniteDescription qualified as DD
import Language.WeakTerm.ToText (MessageNaming, getNamedTypeVars, makeMessageNaming, toTextTypeNamed)
import Language.WeakTerm.WeakTerm qualified as WT
import Logger.Hint
import Path (toFilePath)

describeTypeVars :: Handle -> MessageNaming -> IO T.Text
describeTypeVars h naming = do
  let mainModule = Module.extractModule $ Env.getMainModule (envHandle h)
  let moduleDir = T.pack $ toFilePath $ Module.getModuleRootDir mainModule
  bindingLines <- fmap catMaybes $ forM (getNamedTypeVars naming) $ \(x, name) -> do
    binderHintOrNone <- WeakType.lookupBinderHint (weakTypeHandle h) x
    case binderHintOrNone of
      Just m
        | not (null (hintFilePath m)) ->
            return $ Just $ "  " <> name <> " is bound at " <> showFilePosRelative moduleDir m
      _ ->
        return Nothing
  if null bindingLines
    then return ""
    else return $ "\nwhere:\n" <> T.intercalate "\n" bindingLines

showTypeInMessage :: Handle -> WT.WeakType -> IO T.Text
showTypeInMessage h t = do
  let naming = makeMessageNaming [t]
  description <- describeTypeVars h naming
  return $ toTextTypeNamed DD.localLocator naming t <> description
