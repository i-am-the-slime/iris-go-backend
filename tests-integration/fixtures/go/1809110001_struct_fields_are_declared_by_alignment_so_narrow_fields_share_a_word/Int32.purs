-- | 32-bit integers that wrap around on overflow, on every backend.
-- |
-- | On JavaScript an `Int32` is a plain number kept in 32 bits with `| 0`, on Go it is an
-- | `int32`. Hashes, checksums and random number generators written with `Int32` give the
-- | same results on both.
module Data.Int32
  ( Int32
  , fromInt
  , toInt
  , fromNumber
  , toNumber
  , toUnsignedNumber
  , fromString
  , and
  , (.&.)
  , or
  , (.|.)
  , xor
  , (.^.)
  , shl
  , shr
  , zshr
  , rotateLeft
  , rotateRight
  , complement
  , popCount
  ) where

import Prelude

import Data.Function.Uncurried (Fn2, runFn2)
import Data.Int as Int
import Data.Maybe (Maybe(..))

foreign import data Int32 :: Type

-- | The low 32 bits of an `Int`, as JavaScript's `| 0` keeps them.
fromInt :: Int -> Int32
fromInt = fromIntImpl

foreign import fromIntImpl :: Int -> Int32

toInt :: Int32 -> Int
toInt = toIntImpl

foreign import toIntImpl :: Int32 -> Int

-- | A whole `Number` that fits into 32 bits.
fromNumber :: Number -> Maybe Int32
fromNumber number = Int.fromNumber number >>= fromIntWithinRange

toNumber :: Int32 -> Number
toNumber = toNumberImpl

foreign import toNumberImpl :: Int32 -> Number

-- | The same 32 bits read as an unsigned number, from `0` to `4294967295`.
-- | Handy for printing hashes the way C or `>>> 0` does.
toUnsignedNumber :: Int32 -> Number
toUnsignedNumber = toUnsignedNumberImpl

foreign import toUnsignedNumberImpl :: Int32 -> Number

-- | Decimal digits that fit into 32 bits.
fromString :: String -> Maybe Int32
fromString text = Int.fromString text >>= fromIntWithinRange

fromIntWithinRange :: Int -> Maybe Int32
fromIntWithinRange int
  | int >= toInt bottom && int <= toInt top = Just (fromInt int)
  | otherwise = Nothing

instance Eq Int32 where
  eq = runFn2 equalImpl

foreign import equalImpl :: Fn2 Int32 Int32 Boolean

instance Ord Int32 where
  compare left right = compare (toInt left) (toInt right)

instance Bounded Int32 where
  top = topImpl
  bottom = bottomImpl

foreign import topImpl :: Int32
foreign import bottomImpl :: Int32

instance Show Int32 where
  show int32 = show (toInt int32)

instance Semiring Int32 where
  add = runFn2 addImpl
  zero = fromInt 0
  mul = runFn2 multiplyImpl
  one = fromInt 1

foreign import addImpl :: Fn2 Int32 Int32 Int32

-- | The low 32 bits of the exact product, as `Math.imul` gives them.
foreign import multiplyImpl :: Fn2 Int32 Int32 Int32

instance Ring Int32 where
  sub = runFn2 subtractImpl

foreign import subtractImpl :: Fn2 Int32 Int32 Int32

instance CommutativeRing Int32

-- | Euclidean division as for `Int`: the remainder is never negative,
-- | and dividing by zero gives zero.
instance EuclideanRing Int32 where
  degree = degreeImpl
  div = runFn2 divideImpl
  mod = runFn2 moduloImpl

foreign import degreeImpl :: Int32 -> Int
foreign import divideImpl :: Fn2 Int32 Int32 Int32
foreign import moduloImpl :: Fn2 Int32 Int32 Int32

and :: Int32 -> Int32 -> Int32
and = runFn2 andImpl

infixl 10 and as .&.

foreign import andImpl :: Fn2 Int32 Int32 Int32

or :: Int32 -> Int32 -> Int32
or = runFn2 orImpl

infixl 10 or as .|.

foreign import orImpl :: Fn2 Int32 Int32 Int32

xor :: Int32 -> Int32 -> Int32
xor = runFn2 xorImpl

infixl 10 xor as .^.

foreign import xorImpl :: Fn2 Int32 Int32 Int32

-- | Shifts left by the count modulo 32, as JavaScript's `<<` does.
shl :: Int32 -> Int -> Int32
shl = runFn2 shiftLeftImpl

foreign import shiftLeftImpl :: Fn2 Int32 Int Int32

-- | Shifts right keeping the sign, by the count modulo 32.
shr :: Int32 -> Int -> Int32
shr = runFn2 shiftRightImpl

foreign import shiftRightImpl :: Fn2 Int32 Int Int32

-- | Shifts right filling in zeros, by the count modulo 32.
zshr :: Int32 -> Int -> Int32
zshr = runFn2 zeroFillShiftRightImpl

foreign import zeroFillShiftRightImpl :: Fn2 Int32 Int Int32

-- | Rotates the bits left by the count modulo 32: what falls off the top comes back in at the bottom.
rotateLeft :: Int32 -> Int -> Int32
rotateLeft = runFn2 rotateLeftImpl

foreign import rotateLeftImpl :: Fn2 Int32 Int Int32

rotateRight :: Int32 -> Int -> Int32
rotateRight int32 count = rotateLeft int32 (negate count)

complement :: Int32 -> Int32
complement = complementImpl

foreign import complementImpl :: Int32 -> Int32

-- | How many of the 32 bits are set.
popCount :: Int32 -> Int
popCount = popCountImpl

foreign import popCountImpl :: Int32 -> Int
