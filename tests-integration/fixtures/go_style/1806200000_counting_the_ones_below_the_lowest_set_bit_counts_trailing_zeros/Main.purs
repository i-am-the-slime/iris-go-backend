module Main where

import Prelude

import Data.Int.Bits (complement, (.&.))
import Effect (Effect)
import Effect.Console (logShow)

numbers :: Array Int
numbers = [ 1, 2, 12, 96, 1024, -8, 1073741824, 123456789, -2147418112 ]

onesCount :: Int -> Int
onesCount number
  | number == 0 = 0
  | otherwise = 1 + onesCount (number .&. (number - 1))

belowNegatedLowestBit :: Int -> Int
belowNegatedLowestBit number = onesCount ((number .&. negate number) - 1)

belowComplementedLowestBit :: Int -> Int
belowComplementedLowestBit number = onesCount (complement number .&. (number - 1))

lowestBitPosition :: Int -> Int
lowestBitPosition number = onesCount ((negate number .&. number) - 1) + 100 * onesCount ((number - 1) .&. complement number)

main :: Effect Unit
main = do
  logShow (map belowNegatedLowestBit numbers)
  logShow (map belowComplementedLowestBit numbers)
  logShow (map lowestBitPosition numbers)
