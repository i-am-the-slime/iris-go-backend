module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, sum)
import Data.Map as Map
import Data.Tuple.Nested (type (/\))

type Read = { keys :: Array String, total :: Int, size :: Int, entries :: Array (String /\ Int) }

main :: Array Read
main = do
  let words = Array.range 1 1000 <#> \index -> show ((index * index) `mod` 13)
  let counts = foldl (\counted word -> Map.insertWith (+) word 1 counted) Map.empty words
  let none = foldl (\counted word -> Map.insertWith (+) word 1 counted) Map.empty (Array.filter (_ == "none") words)
  [ { keys: Array.fromFoldable (Map.keys counts), total: sum (Map.values counts), size: Map.size counts, entries: Map.toUnfoldable counts }
  , { keys: Array.fromFoldable (Map.keys none), total: sum (Map.values none), size: Map.size none, entries: Map.toUnfoldable none }
  ]
