module Main where

import Prelude

import Data.Foldable (foldl, sum)
import Data.Map (Map)
import Data.Map as Map
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  log "-- read by its size, lookups and one copy of its entries"
  let counts = countWords [ "pear", "fig", "apple", "fig", "kiwi", "fig", "pear" ]
  let tallies = (Map.toUnfoldable counts :: Array _) <#> \(word /\ count) -> word <> "=" <> show count
  log (show tallies <> " " <> show (Map.size counts) <> " " <> show (Map.lookup "fig" counts))
  log "-- read again after being kept in a record"
  let summary = { counts, total: Map.size counts }
  log (show (Map.lookup "fig" counts) <> " " <> show (Map.lookup "fig" summary.counts) <> " " <> show summary.total)
  log (show (Map.member "kiwi" summary.counts) <> " " <> show (Map.lookup "plum" counts))
  log "-- handed to a function that keeps it, and read after"
  let kept = keep counts
  log (show (Map.size kept.table) <> " " <> show (Map.lookup "apple" kept.table) <> " " <> show (Map.lookup "apple" counts))
  log "-- walked for its values and copied out for its entries"
  let walked = countWords [ "b", "a", "b", "c", "b" ]
  log (show (Map.toUnfoldable walked :: Array _) <> " " <> show (sum (Map.values walked)) <> " " <> show (Map.size walked))

countWords :: Array String -> Map String Int
countWords = foldl (\counted word -> Map.insertWith (+) word 1 counted) Map.empty

keep :: Map String Int -> { table :: Map String Int, size :: Int }
keep table = { table, size: Map.size table }
