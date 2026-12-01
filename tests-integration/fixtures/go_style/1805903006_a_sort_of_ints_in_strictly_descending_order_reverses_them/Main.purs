module Main where

import Prelude

import Data.Array as Array
import Data.String.CodeUnits (toCharArray)
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  log (show (Array.sort [5, 4, 3, 2, 1]))
  log (show (Array.sort [5, 4, 4, 2, 1]))
  log (show (Array.sort [3, 1, 2]))
  log (show (Array.sort ([] :: Array Int)) <> " " <> show (Array.sort [9]))
  let descending = Array.range 10000 1
  let sorted = Array.sort descending
  log (show (Array.take 3 sorted) <> " " <> show (Array.take 3 descending))
  log (show (Array.sort (toCharArray "zyxa")))
