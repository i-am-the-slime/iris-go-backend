module Main where

import Prelude

import Data.Array as Array
import Effect (Effect)
import Effect.Console (log)

lowAndHigh :: Array Int -> { low :: Int, high :: Int }
lowAndHigh numbers = { low: Array.foldl min 1000 numbers, high: Array.foldl max (-1000) numbers }

shiftedSpreads :: Array Int -> Array Int
shiftedSpreads numbers = Array.range 0 2 <#> \shift -> do
  let shifted = numbers <#> (_ + shift * shift)
  (lowAndHigh shifted).high + (lowAndHigh shifted).low

main :: Effect Unit
main = do
  log "-- both fields of folds over a literal, shifted inside a lambda"
  log (show (shiftedSpreads [ 4, -2, 9, 3 ]))
