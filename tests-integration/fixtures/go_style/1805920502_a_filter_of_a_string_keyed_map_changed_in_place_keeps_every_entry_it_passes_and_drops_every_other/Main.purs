module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Map (Map)
import Data.Map as Map
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)

type Store = { entries :: Map String Int, swept :: Int }

step :: Int -> Store -> String -> Store
step clock store key = do
  let written = store { entries = Map.insert key clock store.entries }
  if (clock + 1) `mod` 50 == 0 then sweep clock written else written

sweep :: Int -> Store -> Store
sweep clock store = do
  let kept = Map.filter (\written -> clock - written < 40) store.entries
  store { entries = kept, swept = store.swept + Map.size store.entries - Map.size kept }

main :: Effect Unit
main = do
  let keys = Array.range 0 999 <#> \number -> "key" <> show ((number * 37) `mod` 211)
  let final = foldlWithIndex step { entries: Map.empty, swept: 0 } keys
  log ("swept: " <> show final.swept <> ", kept: " <> show (Map.size final.entries))
  log (show (Map.toUnfoldable final.entries :: Array _))
  log (show (foldl (+) 0 final.entries))
  let halves = Map.filterWithKey (\key value -> key < "key5" && value > 975) final.entries
  log (show (Map.keys halves) <> " " <> show (map (\(key /\ value) -> key <> "=" <> show value) (Map.toUnfoldable final.entries :: Array _) # Array.length))
