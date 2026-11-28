module Main where

import Prelude

import Data.Array as Array
import Data.Char (toCharCode)
import Data.String (toLower, toUpper)
import Data.String.CodeUnits (fromCharArray, toCharArray)
import Data.String.CodeUnits as CodeUnits
import Effect (Effect)
import Effect.Console (log)

lowerLetters :: String -> String
lowerLetters = toLower >>> toCharArray >>> Array.filter (\character -> character >= 'a' && character <= 'z') >>> fromCharArray

upperLetters :: String -> String
upperLetters = toUpper >>> toCharArray >>> Array.filter (\character -> character >= 'A' && character <= 'Z') >>> fromCharArray

withoutSpaces :: String -> String
withoutSpaces text = fromCharArray (Array.filter (_ /= ' ') (toCharArray text))

withoutLowSurrogates :: String -> String
withoutLowSurrogates text = fromCharArray (Array.filter (\character -> toCharCode character < 0xDC00 || toCharCode character > 0xDFFF) (toCharArray text))

main :: Effect Unit
main = do
  log "-- ASCII"
  log (lowerLetters "Hello, World! 42")
  log (upperLetters "Hello, World! 42")
  log (lowerLetters "")
  log (lowerLetters "...")
  log "-- letters that lower or upper into more than one"
  log (lowerLetters "İstanbul")
  log (upperLetters "straße")
  log (show (CodeUnits.length (toLower "İ")))
  log "-- a final sigma looks at the letters before it"
  log (show (toCharArray (toLower "AΣ")))
  log (show (Array.length (Array.filter (_ == 'ς') (toCharArray (toLower "ABCΣ")))))
  log (withoutSpaces (toLower "ABC Σ"))
  log (withoutSpaces (toLower "ABCΣ x"))
  log "-- non-ASCII text after an ASCII prefix"
  log (withoutSpaces "a b ü 😀 c")
  log (lowerLetters "ÀBÇ dé")
  log "-- astral characters are two code units"
  log (withoutSpaces "😀 😁")
  log (show (CodeUnits.length (withoutLowSurrogates "a😀b")))
  log (show (withoutLowSurrogates "a😀b" == "a" <> CodeUnits.take 1 "😀" <> "b"))
