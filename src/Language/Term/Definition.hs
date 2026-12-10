module Language.Term.Definition (Definition (..)) where

import Language.Common.Binder
import Language.Term.Term qualified as TM

data Definition = Definition
  { impParams :: [BinderF TM.Type],
    expParams :: [BinderF TM.Type],
    defaultParams :: [(BinderF TM.Type, TM.Term)],
    codType :: TM.Type,
    body :: TM.Term
  }
