module Main where

import Prelude

import Data.String (Pattern(..), Replacement(..), contains, replaceAll)
import Effect (Effect)
import Effect.Console (log)

escape :: String -> String
escape =
  escapeOne "&" "&amp;"
    >>> escapeOne "<" "&lt;"
    >>> escapeOne "\"" "&#34;"
  where
  escapeOne character entity text
    | contains (Pattern character) text = replaceAll (Pattern character) (Replacement entity) text
    | otherwise = text

guardedByIf :: String -> String
guardedByIf text = if contains (Pattern "ab") text then replaceAll (Pattern "ab") (Replacement "-") text else text

notTheSameText :: String -> String -> String
notTheSameText tested text = if contains (Pattern "a") tested then replaceAll (Pattern "a") (Replacement "b") text else text

main :: Effect Unit
main = do
  log (escape "plain")
  log (escape "Tom & \"Jerry\" <3 & more")
  log (escape "")
  log (guardedByIf "xabyabz")
  log (guardedByIf "none")
  log (notTheSameText "zzz" "aaa")
  log (notTheSameText "a" "aaa")
