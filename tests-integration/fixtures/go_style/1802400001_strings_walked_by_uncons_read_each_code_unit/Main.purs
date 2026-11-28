module Main where

import Prelude

import Data.Char (toCharCode)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits (uncons)
import Effect (Effect)
import Effect.Console (log)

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

codesAlong :: String -> Array Int
codesAlong word = case uncons word of
  Nothing -> []
  Just { head: letter, tail: rest } -> [ toCharCode letter ] <> codesAlong rest

afterFirstDash :: String -> String
afterFirstDash word = case uncons word of
  Nothing -> ""
  Just { head: letter, tail: rest }
    | letter == '-' -> rest
    | otherwise -> afterFirstDash rest

words :: Array String
words = [ "", "a", "banana", "héllo", "😀a", "aé😀", "naïve café", "x🚀🚀y" ]

main :: Effect Unit
main = do
  log "-- vowels counted by a tail call"
  log (show (words <#> countVowels 0))
  log "-- code units added up after the call returns"
  log (show (words <#> sumOfCodes))
  log "-- every code unit, astral characters as two surrogates"
  log (show (words <#> codesAlong))
  log "-- the rest of a word after its first dash"
  log (show ([ "", "-", "ab-cd", "é-😀", "no dash" ] <#> afterFirstDash))
