module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Set as Set
import Effect (Effect)
import Effect.Console (log)

keyGroups :: Array (Array Int)
keyGroups =
  [ [ 0, top ]
  , [ 0, bottom ]
  , [ top, bottom, 1 ]
  , [ bottom, top ]
  , [ top - 1, 5, bottom + 1 ]
  ]

main :: Effect Unit
main = do
  Array.range 0 (Array.length keyGroups - 1) # foldl (\done at -> done *> showGroup at) (pure unit)
  where
  showGroup at = do
    let keys = Array.concat (Array.drop at keyGroups <> Array.take at keyGroups)
    let set = foldl (flip Set.insert) Set.empty keys
    let table = foldl (\m key -> Map.insert key (key == top) m) Map.empty keys
    log (show (Set.member top set) <> " " <> show (Set.member bottom set) <> " " <> show (Set.size set))
    log (show (Map.lookup top table) <> " " <> show (Map.lookup bottom table) <> " " <> show (Map.size table))
