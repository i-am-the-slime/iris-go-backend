module Main where

import Prelude

import Data.Char (toCharCode)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as SCU
import Data.Tuple.Nested ((/\))

-- A parser hands its whole text on unchanged through mutually recursive
-- functions and reads it at one position after another. Each read is a call
-- to the runtime's charAt, which finds positions within the text's ASCII
-- prefix without walking the text from its start.
sumExpression :: String -> Maybe Int
sumExpression text = case expression 0 of
  Just (value /\ end) | end == SCU.length text -> Just value
  _ -> Nothing
  where
  expression at = term at >>= moreTerms
  moreTerms (total /\ at) = case SCU.charAt at text of
    Just '+' -> term (at + 1) >>= \(value /\ end) -> moreTerms ((total + value) /\ end)
    _ -> Just (total /\ at)
  term at = case SCU.charAt at text of
    Just '(' -> expression (at + 1) >>= closing
    _ -> number 0 at
  closing (value /\ at) = case SCU.charAt at text of
    Just ')' -> Just (value /\ (at + 1))
    _ -> Nothing
  number digits at = case SCU.charAt at text of
    Just c | c >= '0' && c <= '9' -> number (digits * 10 + toCharCode c - 48) (at + 1)
    _ | digits > 0 -> Just (digits /\ at)
    _ -> Nothing

main :: Array (Maybe Int)
main =
  [ sumExpression "(1+2)+(30+4)+((5))"
  , sumExpression "(1+2)+(3+x)"
  , sumExpression "(1+2)+(3+4)+é"
  ]
