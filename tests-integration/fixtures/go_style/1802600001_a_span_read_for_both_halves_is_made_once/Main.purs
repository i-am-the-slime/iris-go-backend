module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (sum)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)

sortedNumbers :: Array Int
sortedNumbers = Array.range 1 12

lowAndHigh :: Array Int -> { low :: Int, high :: Int }
lowAndHigh numbers = { low: Array.foldl min 1000 numbers, high: Array.foldl max (-1000) numbers }

spread :: Array Int -> Int
spread numbers = (lowAndHigh numbers).high - (lowAndHigh numbers).low

shiftedSpreads :: Array Int -> Array Int
shiftedSpreads numbers = Array.range 0 2 <#> \shift -> do
  let shifted = numbers <#> (_ + shift * shift)
  (lowAndHigh shifted).high + (lowAndHigh shifted).low

main :: Effect Unit
main = do
  log "-- the elements before the first that fails, and the rest"
  log (show (Array.takeWhile (_ < 5) sortedNumbers /\ Array.dropWhile (_ < 5) sortedNumbers))
  log "-- no element passes"
  log (show (Array.takeWhile (_ < 0) sortedNumbers /\ Array.dropWhile (_ < 0) sortedNumbers))
  log "-- every element passes"
  log (show (Array.takeWhile (_ > 0) sortedNumbers /\ Array.dropWhile (_ > 0) sortedNumbers))
  log "-- an empty array"
  log (show (Array.takeWhile (_ < 5) [] /\ Array.dropWhile (_ < 5) ([] :: Array Int)))
  log "-- two fields of one call"
  log (show (spread (Array.range (-2) 9)))
  log "-- two fields of one call on a value bound inside a lambda"
  log (show (shiftedSpreads (Array.range (-2) 9)))
  log "-- the sum of both halves"
  log (show (sum (Array.takeWhile (_ < 7) sortedNumbers) + sum (Array.dropWhile (_ < 7) sortedNumbers)))
