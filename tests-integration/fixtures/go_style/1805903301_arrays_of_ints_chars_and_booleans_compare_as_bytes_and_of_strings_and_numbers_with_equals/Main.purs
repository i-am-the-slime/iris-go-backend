module Main where

import Prelude

import Data.Array as Array
import Data.Number (nan)
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  let xs = Array.range 1 1000
  log (show (xs == Array.range 1 1000) <> " " <> show (xs == Array.snoc (Array.range 1 999) 0) <> " " <> show (xs == Array.range 1 999) <> " " <> show (xs /= Array.range 1 1000))
  log (show ([] == ([] :: Array Int)) <> " " <> show ([bottom, top] == [bottom, top :: Int]))
  log (show (['a', 'b'] == ['a', 'b']) <> " " <> show (['a', 'b'] == ['a', 'c']))
  log (show ([true, false] == [true, false]) <> " " <> show ([true] == [false]))
  log (show (["ab", ""] == ["ab", ""]) <> " " <> show (["ab"] == ["a"]))
  log (show ([0.0, 1.5] == [-0.0, 1.5]) <> " " <> show ([nan] == [nan]))
  log (show ([[1], [2, 3]] == [[1], [2, 3]]) <> " " <> show ([[1], [2, 3]] == [[1], [2]]))
