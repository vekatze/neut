module Language.Comp.Selector
  ( discardSelector,
    copySelector,
    sizeSelector,
    defaultLabelSelector,
    selectorValue,
    directSize,
  )
where

import Language.Common.SlotSize (slotIntSize)
import Language.Comp.Comp qualified as C

discardSelector :: Integer
discardSelector =
  0

copySelector :: Integer
copySelector =
  1

sizeSelector :: Integer
sizeSelector =
  2

defaultLabelSelector :: Int -> Integer
defaultLabelSelector index =
  3 + toInteger index

selectorValue :: Integer -> C.Value
selectorValue =
  C.Int slotIntSize

directSize :: Integer
directSize =
  -1
