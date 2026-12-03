module Language.Common.BodyPath
  ( BodyPath,
    new,
    fromBaseNameList,
    extend,
    prepend,
    baseName,
    baseNameList,
    reify,
    reflect,
  )
where

import App.Error
import Binary.Derive (deriveBinary)
import Control.Monad
import Data.Hashable
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import GHC.Generics
import Language.Common.BaseName qualified as BN
import Language.Common.Const (nsSep)
import Language.Common.NamePath qualified as NP
import Logger.Hint qualified as H
import Prelude hiding (length)

-- the in-file body path of a name: namespace segments plus the final name
newtype BodyPath = MakeBodyPath
  { segments :: NE.NonEmpty BN.BaseName
  }
  deriving (Generic, Show, Eq, Ord)

instance Hashable BodyPath

reify :: BodyPath -> T.Text
reify bp =
  T.intercalate nsSep $ map BN.reify $ NE.toList $ segments bp

reflect :: H.Hint -> T.Text -> Either Error BodyPath
reflect m rawTxt = do
  let segmentTexts = T.splitOn nsSep rawTxt
  when (any T.null segmentTexts) $ do
    Left $ newError m $ "Invalid name: " <> rawTxt
  bns <- NP.normalize <$> mapM (BN.reflect m) segmentTexts
  case bns of
    [] ->
      Left $ newError m $ "Invalid name: " <> rawTxt
    b : bs ->
      return $ MakeBodyPath {segments = b :| bs}

new :: BN.BaseName -> BodyPath
new base =
  MakeBodyPath {segments = base :| []}

fromBaseNameList :: BN.BaseName -> [BN.BaseName] -> BodyPath
fromBaseNameList b bs =
  MakeBodyPath {segments = b :| bs}

extend :: BodyPath -> [BN.BaseName] -> BodyPath
extend bp rest =
  MakeBodyPath {segments = NE.appendList (segments bp) rest}

prepend :: [BN.BaseName] -> BodyPath -> BodyPath
prepend prefix bp =
  MakeBodyPath {segments = NE.prependList prefix (segments bp)}

baseName :: BodyPath -> BN.BaseName
baseName bp =
  NE.last (segments bp)

baseNameList :: BodyPath -> [BN.BaseName]
baseNameList bp =
  NE.toList (segments bp)

deriveBinary [''BodyPath]
