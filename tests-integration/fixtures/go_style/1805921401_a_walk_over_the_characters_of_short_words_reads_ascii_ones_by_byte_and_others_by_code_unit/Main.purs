module Main where

import Prelude

import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CodeUnits
import Effect (Effect)
import Effect.Console (log)

-- | Every character from the index on is a digit.
digitsFrom :: Int -> String -> Boolean
digitsFrom index word = case CodeUnits.charAt index word of
  Nothing -> true
  Just char -> char >= '0' && char <= '9' && digitsFrom (index + 1) word

main :: Effect Unit
main =
  for_ [ "", "api", "48213", "4821x", "a long field with 1234567890 in it", "12345678901234567890", "é12", "1é2", "😀1", "x😀12" ] \word ->
    log (show word <> " " <> show (digitsFrom 0 word) <> " " <> show (digitsFrom 1 word) <> " " <> show (digitsFrom 2 word))
