module Language.Common.UnusedImportAliases (UnusedImportAliases, isUsedImportAlias) where

import Language.Common.BaseName qualified as BN
import Logger.Hint

type UnusedImportAliases =
  [(BN.BaseName, Hint)]

isUsedImportAlias :: UnusedImportAliases -> BN.BaseName -> Bool
isUsedImportAlias unusedImportAliases importAlias =
  all ((/= importAlias) . fst) unusedImportAliases
