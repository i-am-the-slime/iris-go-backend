module Main where

import Prelude

import Data.Array as Array
import Data.Char (toCharCode)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as SCU
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (logShow)

-- | Sums an arithmetic expression, reading its text by code unit through
-- | mutually recursive functions that hand the whole text on unchanged.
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
    _ | digits > 0 || SCU.charAt (at - 1) text == Just '0' -> Just (digits /\ at)
    _ -> Nothing

-- | The code units of a text read from its end back to its start, as numbers.
codesBackwards :: String -> Array Int
codesBackwards text = Array.mapMaybe (\at -> toCharCode <$> SCU.charAt at text)
  (Array.reverse (Array.range 0 (SCU.length text)))

-- | Where reading a text first finds a code unit that is not ASCII.
firstWide :: String -> Maybe Int
firstWide text = go 0
  where
  go at = case SCU.charAt at text of
    Nothing -> Nothing
    Just c | toCharCode c > 127 -> Just at
    Just _ -> go (at + 1)

sums :: Array String
sums = map (\n -> Array.foldMap (const "(1+2)+") (Array.range 1 n) <> "3")
  [ 1, 10, 13, 14, 40 ]

widened :: Array String
widened = do
  let ascii = Array.foldMap (const "abcdefghij") (Array.range 1 30)
  at <- [ 0, 15, 16, 63, 64, 65, 200, 299 ]
  wide <- [ "é", "日", "😀" ]
  pure (SCU.take at ascii <> wide <> SCU.drop at ascii)

readTwice :: String -> Maybe Int /\ Maybe Int /\ String /\ String
readTwice text = firstWide text /\ firstWide (SCU.take 100 text) /\ SCU.slice 62 67 text /\ SCU.drop 290 text

main :: Effect Unit
main = do
  logShow (map sumExpression sums)
  logShow (sumExpression "(1+2)+(3+x)")
  logShow (map firstWide widened)
  logShow (map readTwice widened)
  logShow (map (\text -> Array.take 4 (codesBackwards (SCU.take 70 text))) widened)
  logShow (Array.length (codesBackwards (Array.foldMap identity widened)))
