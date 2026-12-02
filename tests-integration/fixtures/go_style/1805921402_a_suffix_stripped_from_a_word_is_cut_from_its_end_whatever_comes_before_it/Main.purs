module Main where

import Prelude

import Data.Foldable (for_)
import Data.String (Pattern(..), stripSuffix)
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  for_ words \word -> log (show word <> " ms " <> show (stripSuffix (Pattern "ms") word))
  for_ words \word -> log (show word <> " 😀 " <> show (stripSuffix (Pattern "😀") word))
  for_ words \word -> log (show word <> " empty " <> show (stripSuffix (Pattern "") word))
  where
  words = [ "12ms", "ms", "s", "", "1msms", "1 ms", "é12ms", "😀ms", "12mś", "12😀" ]
