module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.List (List(..), (:))
import Data.Map as Map
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  log "-- every tenth version of a map, kept in a list while the loop inserts on"
  let final /\ history = foldl keepInList (Map.empty /\ Nil) (Array.range 1 50)
  for_ history \m -> log (show (Map.size m) <> " " <> show (Map.lookup 3 m) <> " " <> show (Map.findMax m))
  log (show (Map.size final))
  log "-- every tenth version of a map, kept in an array while the loop inserts on"
  let finalOfArray /\ kept = foldl keepInArray (Map.empty /\ []) (Array.range 1 50)
  for_ kept \m -> log (show (Map.size m) <> " " <> show (Map.findMax m))
  log (show (Map.size finalOfArray))
  log "-- one version of a map, kept by a closure while the loop inserts on"
  let closing = foldl keepInClosure { m: Map.empty, size: \_ -> 0 } (Array.range 1 50)
  log (show (closing.size unit) <> " " <> show (Map.size closing.m))
  where
  keepInList (m /\ history) i = do
    let next = Map.insert (i `mod` 17) i m
    next /\ (if i `mod` 10 == 0 then next : history else history)
  keepInArray (m /\ kept) i = do
    let next = Map.insert i (i * i) m
    next /\ (if i `mod` 10 == 0 then Array.snoc kept next else kept)
  keepInClosure { m, size } i = do
    let next = Map.insert i i m
    { m: next, size: if i == 20 then \_ -> Map.size next else size }
