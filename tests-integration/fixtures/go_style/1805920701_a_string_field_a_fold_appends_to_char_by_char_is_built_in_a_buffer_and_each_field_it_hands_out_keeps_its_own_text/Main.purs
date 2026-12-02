module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.String (joinWith)
import Data.String.CodeUnits as CodeUnits
import Effect (Effect)
import Effect.Console (log)

splitLine :: String -> Array String
splitLine line = do
  let state = foldl step { fields: [], current: "", quoted: false } (CodeUnits.toCharArray line)
  Array.snoc state.fields state.current
  where
  step state char
    | char == '"' = state { quoted = not state.quoted }
    | char == ',' && not state.quoted = state { fields = Array.snoc state.fields state.current, current = "" }
    | otherwise = state { current = state.current <> CodeUnits.singleton char }

shown :: Array String -> String
shown fields = "[" <> joinWith "|" fields <> "]"

main :: Effect Unit
main = do
  for_ lines \line -> log (shown (splitLine line))
  let longest = splitLine (joinWith "," (Array.replicate 3 (joinWith "" (Array.replicate 40 "abc"))))
  log (show (Array.length longest) <> " " <> show (map CodeUnits.length longest))
  where
  lines =
    [ "ab,cd,ef"
    , "longer field,x,"
    , ",,"
    , ""
    , "\"quoted, with comma\",plain"
    , "café,naïve,日本"
    , "smile 😀,🎉🎉,x😀y"
    ]
