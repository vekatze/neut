module Language.Common.ExactFloat
  ( ExactFloat (..),
    Sign (..),
    doubleToExactFloat,
    integerToExactFloat,
    integerLog2,
    roundExactFloat,
    roundToFloatSize,
    showExactFloat,
  )
where

import Data.Bits (shiftL, testBit)
import Data.Ratio (denominator, numerator)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import Language.Common.PrimNumSize (FloatSize (..))

data Sign
  = Plus
  | Minus
  deriving (Eq, Show)

data ExactFloat
  = Finite Sign Rational
  | Infinity Sign
  | NotANumber Sign
  deriving (Eq, Show)

data FloatFormat = FloatFormat
  { precision :: Integer,
    minExponent :: Integer,
    maxExponent :: Integer
  }

getFloatFormat :: FloatSize -> FloatFormat
getFloatFormat size =
  case size of
    FloatSize16 ->
      FloatFormat {precision = 11, minExponent = -14, maxExponent = 15}
    FloatSize32 ->
      FloatFormat {precision = 24, minExponent = -126, maxExponent = 127}
    FloatSize64 ->
      FloatFormat {precision = 53, minExponent = -1022, maxExponent = 1023}

doubleToExactFloat :: Double -> ExactFloat
doubleToExactFloat x
  | isNaN x =
      NotANumber $ getDoubleSign x
  | isInfinite x =
      Infinity $ getDoubleSign x
  | otherwise =
      Finite (getDoubleSign x) (abs $ toRational x)

integerToExactFloat :: Integer -> ExactFloat
integerToExactFloat n =
  Finite (if n < 0 then Minus else Plus) (fromInteger $ abs n)

getDoubleSign :: Double -> Sign
getDoubleSign x =
  if testBit (castDoubleToWord64 x) 63 then Minus else Plus

roundExactFloat :: FloatSize -> ExactFloat -> Double
roundExactFloat size value =
  case value of
    Finite sign magnitude ->
      applySign sign $ roundMagnitude (getFloatFormat size) magnitude
    Infinity sign ->
      applySign sign (1 / 0)
    NotANumber Plus ->
      castWord64ToDouble 0x7ff8000000000000
    NotANumber Minus ->
      castWord64ToDouble 0xfff8000000000000

roundToFloatSize :: FloatSize -> Double -> Double
roundToFloatSize size x =
  if isNaN x
    then x
    else roundExactFloat size (doubleToExactFloat x)

showExactFloat :: ExactFloat -> String
showExactFloat =
  show . roundExactFloat FloatSize64

applySign :: Sign -> Double -> Double
applySign sign x =
  case sign of
    Plus ->
      x
    Minus ->
      negate x

roundMagnitude :: FloatFormat -> Rational -> Double
roundMagnitude format magnitude
  | magnitude == 0 =
      0
  | otherwise = do
      let e = max (minExponent format) (floorLog2 magnitude)
      let scale = e - (precision format - 1)
      let mantissa = roundHalfEven (magnitude / 2 ^^ scale)
      let rounded = fromInteger mantissa * 2 ^^ scale
      if rounded > getLargestFinite format
        then 1 / 0
        else fromRational rounded

getLargestFinite :: FloatFormat -> Rational
getLargestFinite format =
  fromInteger (2 ^ precision format - 1) * 2 ^^ (maxExponent format - precision format + 1)

roundHalfEven :: Rational -> Integer
roundHalfEven x = do
  let lower = floor x
  let fraction = x - fromInteger lower
  case compare fraction (1 / 2) of
    LT ->
      lower
    GT ->
      lower + 1
    EQ ->
      if even lower then lower else lower + 1

floorLog2 :: Rational -> Integer
floorLog2 x = do
  let guess = integerLog2 (numerator x) - integerLog2 (denominator x)
  if 2 ^^ guess <= x then guess else guess - 1

integerLog2 :: Integer -> Integer
integerLog2 n =
  findBitLength n 1 - 1

findBitLength :: Integer -> Integer -> Integer
findBitLength n upper =
  if shiftL 1 (fromInteger upper) > n
    then searchBitLength n (upper `div` 2) upper
    else findBitLength n (upper * 2)

searchBitLength :: Integer -> Integer -> Integer -> Integer
searchBitLength n lower upper
  | upper - lower <= 1 =
      upper
  | otherwise = do
      let middle = (lower + upper) `div` 2
      if shiftL 1 (fromInteger middle) > n
        then searchBitLength n lower middle
        else searchBitLength n middle upper
