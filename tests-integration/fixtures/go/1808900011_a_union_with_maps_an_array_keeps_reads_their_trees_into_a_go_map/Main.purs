module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (sum)
import Data.Map (Map)
import Data.Map as Map

pairs :: Array (Map String Int)
pairs = map (\i -> Map.insert (show (i `mod` 7)) i (Map.singleton (show (i `mod` 5)) 1)) (Array.range 1 40)

main :: Array Int
main = do
  let merged = Array.foldl (\acc pair -> Map.unionWith (\old new -> old * 2 + new) acc pair) Map.empty pairs
  [ Map.size merged, sum merged ]
