module Main where

import Prelude

import Data.Array as Array
import Data.Enum (toEnum)
import Data.Maybe (maybe)
import Data.String as String
import Data.String.CodeUnits as CodeUnits
import Data.String.Extra (camelCase, kebabCase, levenshtein, pascalCase, snakeCase, sorensenDiceCoefficient, upperCaseFirst, words)
import Effect (Effect)
import Effect.Console (log)

-- Levenshtein distance and the Sørensen–Dice coefficient count UTF-16 code units, as the
-- JavaScript implementations index strings: an astral character is two, and a lone surrogate one.
main :: Effect Unit
main = do
  Array.foldMap (\(Pair a b) -> [ show a <> " " <> show b <> ": " <> show (levenshtein a b) <> " " <> show (sorensenDiceCoefficient a b) ]) pairs
    # map log
    # Array.foldl (*>) (pure unit)
  log $ String.joinWith " | " (map (\text -> camelCase text <> " " <> pascalCase text <> " " <> kebabCase text <> " " <> snakeCase text <> " " <> upperCaseFirst text <> " " <> show (words text)) phrases)
  where
  pairs =
    [ Pair "" "", Pair "" "abc", Pair "abc" "", Pair "kitten" "sitting", Pair "flaw" "lawn", Pair "night" "nacht"
    , Pair "aaaa" "aa", Pair "a" "a", Pair "ab" "ba", Pair "😀x" "😁x", Pair "𝐀𝐁" "𝐀", Pair "héllo" "hello"
    , Pair (lone 0xD83D) "😀", Pair "the quick brown fox" "the quack brown box", Pair "aaaaa" "aaa"
    ]
  phrases = [ "hello world", "XMLHttpRequest parser", "  some_snake-case Words  ", "émile zola" ]
  lone unit = maybe "" CodeUnits.singleton (toEnum unit)

data Pair = Pair String String
