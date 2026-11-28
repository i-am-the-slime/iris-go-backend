module Main where

import Prelude

import Data.String.CodeUnits as String
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)

firstWord :: String -> String
firstWord text = String.takeWhile (_ /= ' ') text <> "|" <> String.dropWhile (_ /= ' ') text

differentStops :: String -> String
differentStops text = String.takeWhile (_ /= ' ') text <> "|" <> String.dropWhile (_ /= ',') text

stoppedAt :: Array Char -> String -> Array String
stoppedAt stops text = stops <#> \stop -> String.takeWhile (_ /= stop) text <> "|" <> String.dropWhile (_ /= stop) text

main :: Effect Unit
main = do
  log "-- the first word and the rest"
  log (firstWord "hello wide world")
  log "-- no space"
  log (firstWord "single")
  log "-- an empty string"
  log (firstWord "")
  log "-- astral characters before the space"
  log (firstWord "😀a b")
  log "-- two different predicates stay apart"
  log (differentStops "one two,three")
  log "-- a predicate reading a lambda's parameter"
  log (show (stoppedAt [ ' ', ',', 'x' ] "one two,three"))
  log "-- both halves as a tuple"
  log (show (String.takeWhile (_ < 'n') "melon" /\ String.dropWhile (_ < 'n') "melon"))
