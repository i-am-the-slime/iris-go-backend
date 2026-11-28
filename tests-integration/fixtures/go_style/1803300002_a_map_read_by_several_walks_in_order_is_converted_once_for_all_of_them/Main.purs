module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, sum)
import Data.Map (Map)
import Data.Map as Map
import Data.Set as Set
import Data.Tuple.Nested (type (/\))
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  log "-- counts read in order by keys, values and entries, and by size"
  report (wordCounts [ "pear", "fig", "apple", "fig", "pear", "fig" ])
  log "-- counts of no words"
  report (wordCounts [])
  log "-- counts read in order, then written"
  let counts = wordCounts [ "kiwi", "fig", "kiwi" ]
  log (show (Array.fromFoldable (Map.keys counts)) <> " " <> show (sum (Map.values counts)))
  let more = Map.insert "apple" 5 counts
  log (show (Map.toUnfoldable more :: Array (String /\ Int)) <> " " <> show (Map.toUnfoldable counts :: Array (String /\ Int)))
  log "-- counts read in order at every element of an array"
  let seen = wordCounts [ "plum", "fig", "plum" ]
  log (show (Array.range 1 3 <#> \times -> times * sum (Map.values seen) + Map.size seen))
  log (show (Set.toUnfoldable (Map.keys seen) :: Array String))

report :: Map String Int -> Effect Unit
report counts = do
  let entries = Map.toUnfoldable counts :: Array (String /\ Int)
  log (show (Array.fromFoldable (Map.keys counts)) <> " " <> show (Array.fromFoldable (Map.values counts)))
  log (show entries <> " " <> show (Map.size counts) <> " " <> show (sum (Map.values counts)))

wordCounts :: Array String -> Map String Int
wordCounts words = foldl (\counts word -> Map.insertWith (+) word 1 counts) Map.empty words
