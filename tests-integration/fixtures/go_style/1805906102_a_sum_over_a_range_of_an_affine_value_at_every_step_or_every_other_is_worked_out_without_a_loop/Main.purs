module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (sum)
import Effect (Effect)
import Effect.Console (log)

sumEvens :: Int -> Int -> Int
sumEvens low high = Array.foldl (+) 0 (Array.filter (\x -> x `mod` 2 == 0) (Array.range low high))

sumOddTriples :: Int -> Int -> Int
sumOddTriples low high =
  Array.foldl (+) 0 (map (\x -> 3 * x - 7) (Array.filter (\x -> x `mod` 2 /= 0) (Array.range low high)))

sumAffine :: Int -> Int -> Int -> Int
sumAffine low high scale = Array.foldl (\total x -> total + scale * x + 5) 0 (Array.range low high)

countDown :: Int -> Int -> Int
countDown low high = Array.foldl (-) 1000 (Array.range high low)

main :: Effect Unit
main = do
  let bounds = Array.range (-6) 9
  log (show (bounds <#> \high -> sumEvens (-3) high))
  log (show (bounds <#> \low -> sumEvens low 4))
  log (show (bounds <#> \high -> sumOddTriples (high - 5) high))
  log (show (bounds <#> \scale -> sumAffine (-2) (scale * 3) scale))
  log (show (bounds <#> \high -> countDown (-1) high))
  log (show (sum (bounds <#> \high -> sumEvens high (-high))))
