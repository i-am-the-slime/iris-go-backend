module Main where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))

digitsLeft :: Array Int -> Array Int -> Array Int
digitsLeft grid peers = Array.difference (Array.range 1 9) (peers <#> \square -> fromMaybe 0 (Array.index grid square))
  where
  fromMaybe fallback = case _ of
    Nothing -> fallback
    Just value -> value

numbersLeft :: Array Int -> Array Int
numbersLeft taken = Array.difference (Array.range 1 100) taken

wordsLeft :: Array String -> Array String -> Array String
wordsLeft = Array.difference

main :: Array Int -> Array Int -> Array String -> { digits :: Array Int, numbers :: Array Int, words :: Array String }
main grid peers words = { digits: digitsLeft grid peers, numbers: numbersLeft peers, words: wordsLeft words [ "the", "a" ] }
