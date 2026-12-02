module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)

type Tally = { logs :: Array (Array Int), hits :: Int }

type State = { tallies :: Map String Tally, total :: Int }

record :: State -> Int -> State
record state i = do
  let key = "key-" <> show (i `mod` 5)
  let tally = fromMaybe { logs: [ [], [] ], hits: 0 } (Map.lookup key state.tallies)
  let slot = i `mod` 2
  let logged = Array.snoc (fromMaybe [] (Array.index tally.logs slot)) i
  if i `mod` 7 == 0 then store state key tally { hits = tally.hits + 1 }
  else store state key tally { logs = fromMaybe tally.logs (Array.updateAt slot logged tally.logs) }

store :: State -> String -> Tally -> State
store state key tally = state { tallies = Map.insert key tally state.tallies, total = state.total + 1 }

type Visits = { days :: Array Int }

visit :: Map Int Visits -> Int -> Map Int Visits
visit visits day = do
  let key = day `mod` 4
  let seen = fromMaybe { days: [] } (Map.lookup key visits)
  Map.insert key { days: Array.snoc seen.days day } visits

main :: Effect Unit
main = do
  let final = foldl record { tallies: Map.empty, total: 0 } (Array.range 1 60)
  log (show final.total)
  for_ (Map.toUnfoldable final.tallies :: Array _) \(key /\ tally) -> log (key <> " " <> show tally.hits <> " " <> show tally.logs)
  log (show (Map.toUnfoldable (foldl visit Map.empty (Array.range 1 30)) :: Array _))
