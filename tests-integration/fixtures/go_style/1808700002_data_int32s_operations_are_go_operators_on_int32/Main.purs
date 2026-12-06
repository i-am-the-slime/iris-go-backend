module Main where

import Prelude

import Data.Array (range)
import Data.Char (toCharCode)
import Data.Foldable (foldl, for_)
import Data.Int32 (Int32, complement, fromInt, popCount, rotateLeft, rotateRight, shl, shr, toInt, toNumber, toUnsignedNumber, zshr, (.&.), (.^.), (.|.))
import Data.String.CodeUnits (toCharArray)
import Effect (Effect)
import Effect.Console (log)

fnv1a :: String -> Int32
fnv1a text = foldl hashByte (fromInt (-2128831035)) (toCharArray text <#> toCharCode)
  where
  hashByte hash byte = (hash .^. fromInt byte) * fromInt 16777619

scramble :: Int32 -> Int32
scramble block = rotateLeft (block * fromInt (-862048943)) 15 * fromInt 461845907

xorshift :: Int32 -> Int32
xorshift state0 = do
  let state1 = state0 .^. (state0 `shl` 13)
  let state2 = state1 .^. (state1 `zshr` 17)
  state2 .^. (state2 `shl` 5)

edges :: Array Int32
edges = fromInt <$> [ 0, 1, -1, 7, -7, 46341, -2147483647, 2147483647, -2147483648 ]

counts :: Array Int
counts = [ -33, -1, 0, 1, 15, 31, 32, 33 ]

describe :: Int32 -> Int32 -> String
describe left right = show
  [ left + right, left - right, left * right, left / right, left `mod` right
  , left .&. right, left .|. right, left .^. right
  ]
  <> " " <> show (left == right) <> " " <> show (compare left right)

shifts :: Int32 -> Int -> String
shifts value count = show
  [ value `shl` count, value `shr` count, value `zshr` count
  , rotateLeft value count, rotateRight value count
  ]

main :: Effect Unit
main = do
  log "constants"
  log (describe top (fromInt 1))
  log (describe bottom (fromInt (-1)))
  log (describe (fromInt 7) zero)
  log (describe (fromInt (-7)) (fromInt 2))
  log (describe (fromInt (1500000000 * 2)) (fromInt (-1250000000 * 4)))
  log (shifts (fromInt (-8)) 33)
  log (shifts bottom (-1))
  log (show [ complement top, scramble (fromInt 1), xorshift (fromInt 42) ])
  log (show [ popCount bottom, toInt (fromInt (65536 * 65536 + 1)) ])
  log (show [ toNumber bottom, toUnsignedNumber (fromInt (-1)) ])
  log "values"
  for_ edges \left -> for_ edges \right -> log (describe left right)
  for_ edges \value -> for_ counts \count -> log (shifts value count)
  for_ edges \value -> log (show [ toInt value, popCount value, toInt (complement value) ] <> " " <> show [ toNumber value, toUnsignedNumber value ])
  log "hashes"
  for_ [ "", "a", "foobar", "The quick brown fox jumps over the lazy dog" ] \text ->
    log (show (toUnsignedNumber (fnv1a text)))
  log (show (foldl (\state _ -> xorshift state) (fromInt (-1831433054)) (range 1 1000)))
  log (show (foldl (\hash index -> scramble (hash .^. fromInt index)) zero (range 1 1000)))
