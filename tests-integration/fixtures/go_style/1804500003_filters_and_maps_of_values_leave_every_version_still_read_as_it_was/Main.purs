module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (all, any, foldl, foldr, sum)
import Data.FoldableWithIndex (foldlWithIndex, foldrWithIndex)
import Data.FunctorWithIndex (mapWithIndex)
import Data.Map (Map)
import Data.Map as Map
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  log "-- a filter whose map is read after it"
  let counts = countWords [ "pear", "fig", "apple", "fig", "kiwi", "fig", "pear" ]
  let often = Map.filter (_ > 1) counts
  log (show (Map.toUnfoldable often :: Array _) <> " " <> show (Map.toUnfoldable counts :: Array _))
  log "-- a map of values whose map is written after it"
  let doubled = counts <#> (_ * 2)
  let more = Map.insert "plum" 9 counts
  log (show (Map.toUnfoldable doubled :: Array _) <> " " <> show (Map.toUnfoldable more :: Array _))
  log "-- a helper that filters a map its caller reads again"
  let kept = clearRare counts
  log (show (Map.keys kept) <> " " <> show (Map.keys counts))
  log "-- walks between writes of a map a loop owns"
  log (show (walked 40))
  log "-- folds with keys, and searches, of string keys in code-unit order"
  let named = countWords [ "b", "a", "B", "é", "ab", "A" ]
  log (foldrWithIndex (\key count rest -> key <> show count <> rest) "" named)
  log (foldlWithIndex (\key acc count -> acc <> key <> show count) "" named)
  log (show (any (_ > 1) named) <> " " <> show (all (_ > 0) named) <> " " <> show (all (_ > 1) (Map.empty :: Map String Int)))
  log (show (mapWithIndex (\key count -> key <> show count) named))

countWords :: Array String -> Map String Int
countWords = foldl (\counted word -> Map.insertWith (+) word 1 counted) Map.empty

clearRare :: Map String Int -> Map String Int
clearRare counts = do
  let alias = counts
  Map.filter (_ > 1) alias

walked :: Int -> Array String
walked count = (foldl step { table: Map.empty, seen: [] } (Array.range 1 count)).seen
  where
  step { table, seen } index = do
    let table' = if index `mod` 3 == 0 then Map.filter (\value -> value `mod` 2 == 0) table else Map.insert (index * 7 `mod` 11) index table
    let table'' = if index `mod` 5 == 0 then table' <#> (_ + 1) else table'
    let seen' = if index `mod` 4 == 0 then Array.snoc seen (show (Array.fromFoldable (Map.values table'')) <> show (sum table'') <> foldr (\value rest -> show value <> rest) "" table'') else seen
    { table: table'', seen: seen' }
