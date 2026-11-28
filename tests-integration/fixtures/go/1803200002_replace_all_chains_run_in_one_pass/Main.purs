module Main where

import Prelude

import Data.String (Pattern(..), Replacement(..), joinWith, replaceAll)
import Data.Tuple.Nested (type (/\), (/\))

escape :: String -> String
escape = replaceAll (Pattern "\\") (Replacement "\\\\")
  >>> replaceAll (Pattern "\"") (Replacement "\\\"")
  >>> replaceAll (Pattern "\n") (Replacement "\\n")
  >>> replaceAll (Pattern "\t") (Replacement "\\t")

forwards :: String -> String
forwards = replaceAll (Pattern "a") (Replacement "b") >>> replaceAll (Pattern "b") (Replacement "c")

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

main :: Array String
main =
  [ escape "say \"hi\"\n"
  , forwards "abcab"
  , dropped "a-x-b"
  , dollars "abba"
  , longer "abxab"
  , fields [ "na\"me" /\ "x\\y" ]
  ]
