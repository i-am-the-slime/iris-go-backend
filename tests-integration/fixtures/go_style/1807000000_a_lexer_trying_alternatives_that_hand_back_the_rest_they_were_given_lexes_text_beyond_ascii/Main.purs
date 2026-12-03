module Main where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as SCU
import Effect (Effect)
import Effect.Console (logShow)

data Lexed a = Failed String | Lexed a String

-- | Lexes the first alternative that consumes input, as a parser combinator's `<|>` does:
-- | a step that fails without consuming hands back the rest it was given.
alt :: forall a. (String -> Lexed a) -> (String -> Lexed a) -> String -> Lexed a
alt first second str = case first str of
  Failed rest
    | SCU.length str == SCU.length rest -> second str
    | otherwise -> Failed rest
  lexed -> lexed

char :: Char -> String -> Lexed String
char wanted str =
  if SCU.singleton wanted == SCU.take 1 str then Lexed (SCU.singleton wanted) (SCU.drop 1 str)
  else Failed str

-- | A word runs up to the next space or bracket; the rest after it drops the word's code units.
word :: String -> Lexed String
word str = case SCU.takeWhile (\c -> c /= ' ' && c /= '(' && c /= ')') str of
  found
    | found /= "" -> Lexed found (SCU.drop (SCU.length found) str)
    | otherwise -> Failed str

spaces :: String -> Lexed String
spaces str = case SCU.takeWhile (_ == ' ') str of
  found
    | found /= "" -> Lexed found (SCU.drop (SCU.length found) str)
    | otherwise -> Failed str

token :: String -> Lexed String
token = char '(' `alt` char ')' `alt` spaces `alt` word

tokens :: String -> Array String
tokens str = case token str of
  Lexed found rest -> Array.cons found (tokens rest)
  Failed rest -> [ "stopped at " <> show (SCU.length rest) <> " code units" ]

main :: Effect Unit
main = do
  logShow (tokens "(map 😀 (ëins zwei))")
  logShow (tokens "𝔘𝔫𝔦 (code)  units")
  logShow (tokens "")
  logShow (tokens "plain (ascii words)")
