module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  log "-- every old version is kept and read after its next one is written"
  let final = foldl step { counts: Map.empty, history: [] } (Array.range 1 12)
  log (show (final.history <#> \old -> Map.toUnfoldable old :: Array _))
  log (show (Map.toUnfoldable final.counts :: Array _))
  log "-- an old version is read by a lookup after the write"
  log (show (foldl compare' { table: Map.empty, seen: [] } (Array.range 1 8)).seen)

type State = { counts :: Map Int Int, history :: Array (Map Int Int) }

step :: State -> Int -> State
step state n = do
  let count = fromMaybe 0 (Map.lookup (n `mod` 3) state.counts)
  state { counts = Map.insert (n `mod` 3) (count + n) state.counts, history = Array.snoc state.history state.counts }

compare' :: { table :: Map Int Int, seen :: Array String } -> Int -> { table :: Map Int Int, seen :: Array String }
compare' { table, seen } n = do
  let next = Map.insert (n `mod` 4) n table
  { table: next, seen: Array.snoc seen (show (Map.lookup (n `mod` 4) table) <> "->" <> show (Map.lookup (n `mod` 4) next)) }
