module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  log "-- one version handed to a function that writes it, three times"
  let cache = put 2 2 (put 1 1 (emptyCache 2))
  let one /\ afterOne = get 1 cache
  let two /\ afterTwo = get 2 (put 3 3 afterOne)
  let afterFour = put 4 4 afterTwo
  let oneAgain /\ _ = get 1 afterFour
  let three /\ _ = get 3 afterFour
  let four /\ afterLast = get 4 afterFour
  log (show ([ one, two, oneAgain, three, four ] <#> fromMaybe (-1)))
  log (show (Map.toUnfoldable afterFour.entries :: Array _) <> " " <> show (Map.toUnfoldable afterLast.entries :: Array _))
  log "-- a loop that hands its only version on every turn"
  let looped = foldl (\state key -> (snd' (get (key `mod` 5) (put key (key * 10) state)))) (emptyCache 3) (Array.range 1 12)
  log (show (Map.toUnfoldable looped.entries :: Array _) <> " " <> show looped.clock)
  log "-- a version kept and read after its next one is written in a loop"
  log (show (history (Array.range 1 6)))
  where
  snd' (_ /\ second) = second

type Cache = { capacity :: Int, clock :: Int, entries :: Map Int Int, used :: Map Int Int }

emptyCache :: Int -> Cache
emptyCache capacity = { capacity, clock: 0, entries: Map.empty, used: Map.empty }

get :: Int -> Cache -> Maybe Int /\ Cache
get key cache = case Map.lookup key cache.entries of
  Nothing -> Nothing /\ cache
  Just value -> Just value /\ put key value cache

put :: Int -> Int -> Cache -> Cache
put key value cache = do
  let evicted = if Map.member key cache.entries || Map.size cache.entries < cache.capacity then cache else evict cache
  evicted
    { clock = evicted.clock + 1
    , entries = Map.insert key value evicted.entries
    , used = Map.insert key evicted.clock evicted.used
    }

evict :: Cache -> Cache
evict cache = do
  let oldest = foldl (\found (key /\ time) -> if time < found.time then { key, time } else found) { key: -1, time: cache.clock } (Map.toUnfoldable cache.used :: Array _)
  cache { entries = Map.delete oldest.key cache.entries, used = Map.delete oldest.key cache.used }

history :: Array Int -> Array (Array Int)
history = _.seen <<< foldl step { table: Map.empty, seen: [] }
  where
  step { table, seen } key = do
    let next = Map.insert key (key * key) table
    { table: next, seen: Array.snoc seen [ Map.size table, Map.size next ] }
