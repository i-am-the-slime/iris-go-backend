module Main where

import Prelude

import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as SCU
import Effect (Effect)
import Effect.Console (logShow)

-- | Drops the characters a predicate accepts, one at a time.
dropWhile :: (Char -> Boolean) -> String -> String
dropWhile accepted text = case SCU.charAt 0 text of
  Just char | accepted char -> dropWhile accepted (SCU.drop 1 text)
  _ -> text

-- | Splits a text into words, stopping as soon as a step consumes nothing.
words :: String -> Array String
words text = do
  let rest = dropWhile (_ /= ' ') text
  let word = SCU.take (SCU.length text - SCU.length rest) text
  let afterSpaces = dropWhile (_ == ' ') rest
  if SCU.length afterSpaces == SCU.length text then []
  else if SCU.length rest /= SCU.length text then [ word ] <> words afterSpaces
  else words afterSpaces

main :: Effect Unit
main = do
  logShow (words "ein ∀ wort → zwei 😀 drei")
  logShow (words "  leading and trailing  ")
  logShow (words "")
  logShow (SCU.length "é" == SCU.length "ab")
  logShow (SCU.length "😀" == SCU.length "ab")
  logShow (SCU.length (SCU.drop 1 "😀x") == SCU.length "😀x")
