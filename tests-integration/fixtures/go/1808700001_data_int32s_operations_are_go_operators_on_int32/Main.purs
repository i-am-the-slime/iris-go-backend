module Main where

import Prelude

import Data.Foldable (foldl)
import Data.Int32 (Int32, fromInt, rotateLeft, shl, toInt, zshr, (.^.), (.|.))

-- | Int32 arithmetic is Go's wrapping operators on int32, with constants Go takes as int32s.
fnv1a :: Array Int -> Int32
fnv1a = foldl (\hash byte -> (hash .^. fromInt byte) * fromInt 16777619) (fromInt (-2128831035))

-- | Rotations are math/bits' RotateLeft32 and shifts take their count modulo 32.
scramble :: Int32 -> Int32
scramble block = rotateLeft (block * fromInt (-862048943)) 15 * fromInt 461845907 + fromInt (-430675100)

placeByte :: Int -> Int -> Int32
placeByte index byte = fromInt byte `shl` (8 * index)

avalanche :: Int32 -> Int32
avalanche hash = do
  let mixed = (hash .^. (hash `zshr` 16)) * fromInt (-2048144789)
  mixed .|. (mixed `zshr` 13)

-- | div and mod are Euclidean like Int's, a zero divisor gives zero.
bucket :: Int32 -> Int32 -> Int
bucket hash buckets = toInt (hash `mod` buckets) + toInt (hash / fromInt 1000)

-- | Operations on constants are worked out with wrapping, which Go would reject as overflows.
wrapped :: Array Int32
wrapped = [ top + one, bottom / fromInt (-1), fromInt 1 `shl` 31, top * top ]

isEmptyHash :: Int32 -> Boolean
isEmptyHash hash = hash == fromInt (-2128831035)

main :: Array String
main = do
  let hash = fnv1a [ 102, 111, 111 ]
  [ show [ hash, scramble hash, placeByte 3 255, avalanche hash ]
  , show [ bucket hash (fromInt 64), bucket hash zero ]
  , show wrapped <> " " <> show (isEmptyHash hash)
  ]
