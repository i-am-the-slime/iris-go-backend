module Main where

import Prelude

import Data.String (Pattern(..), Replacement(..), joinWith, replaceAll)
import Data.String.CodeUnits as CodeUnits
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)

escape :: String -> String
escape = replaceAll (Pattern "\\") (Replacement "\\\\")
  >>> replaceAll (Pattern "\"") (Replacement "\\\"")
  >>> replaceAll (Pattern "\n") (Replacement "\\n")
  >>> replaceAll (Pattern "\t") (Replacement "\\t")

quoteFirst :: String -> String
quoteFirst = replaceAll (Pattern "\"") (Replacement "\\\"")
  >>> replaceAll (Pattern "\\") (Replacement "\\\\")

forwards :: String -> String
forwards = replaceAll (Pattern "a") (Replacement "b") >>> replaceAll (Pattern "b") (Replacement "c")

backwards :: String -> String
backwards = replaceAll (Pattern "b") (Replacement "c") >>> replaceAll (Pattern "a") (Replacement "b")

doubled :: String -> String
doubled = replaceAll (Pattern "a") (Replacement "aa") >>> replaceAll (Pattern "a") (Replacement "b")

dropped :: String -> String
dropped = replaceAll (Pattern "-") (Replacement "") >>> replaceAll (Pattern "x") (Replacement "y")

dollars :: String -> String
dollars = replaceAll (Pattern "a") (Replacement "[$&]") >>> replaceAll (Pattern "b") (Replacement "c")

longer :: String -> String
longer = replaceAll (Pattern "ab") (Replacement "x") >>> replaceAll (Pattern "x") (Replacement "ab")

quote :: String -> String
quote text = "\"" <> escape text <> "\""

fields :: Array (String /\ String) -> String
fields entries = "{" <> joinWith "," (entries <#> \(key /\ value) -> quote key <> ":" <> quote value) <> "}"

main :: Effect Unit
main = do
  log "-- escapes in their order"
  log (escape "say \"hi\"\\n\tgrüß 😀\n")
  log (quoteFirst "a\"b\\c")
  log (escape "a\"b\\c")
  log "-- a later pattern in an earlier replacement is replaced"
  log (forwards "abcab")
  log (backwards "abcab")
  log (doubled "banana")
  log "-- deleting joins surrogate halves"
  log (show (CodeUnits.length (dropped (CodeUnits.take 1 "😀" <> "-" <> CodeUnits.drop 1 "😀"))))
  log (show (dropped (CodeUnits.take 1 "😀" <> "-x-" <> CodeUnits.drop 1 "😀") == CodeUnits.take 1 "😀" <> "y" <> CodeUnits.drop 1 "😀"))
  log (dropped (CodeUnits.take 1 "😀" <> "--" <> CodeUnits.drop 1 "😀" <> "x"))
  log "-- dollar patterns in a replacement"
  log (dollars "abba")
  log "-- longer patterns"
  log (longer "abxab")
  log "-- nothing to replace"
  log (escape "")
  log (escape "plain ünïcödé")
  log "-- inside a built string"
  log (fields [ "na\"me" /\ "x\\y", "tab\t" /\ "line\nbreak", "" /\ "" ])
  log (fields [])
