module Main where

import Prelude

import Data.Char (toCharCode)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits (uncons)

countVowels :: Int -> String -> Int
countVowels count word = case uncons word of
  Nothing -> count
  Just { head: letter, tail: rest } -> countVowels (if isVowel letter then count + 1 else count) rest
  where
  isVowel letter = letter == 'a' || letter == 'e' || letter == 'i' || letter == 'o' || letter == 'u'

sumOfCodes :: String -> Int
sumOfCodes word = case uncons word of
  Nothing -> 0
  Just { head: letter, tail: rest } -> toCharCode letter + sumOfCodes rest

afterFirstDash :: String -> String
afterFirstDash word = case uncons word of
  Nothing -> ""
  Just { head: letter, tail: rest }
    | letter == '-' -> rest
    | otherwise -> afterFirstDash rest

main :: Array String -> { vowels :: Array Int, codes :: Array Int, afterDashes :: Array String }
main words = { vowels: words <#> countVowels 0, codes: words <#> sumOfCodes, afterDashes: words <#> afterFirstDash }
