module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  log "-- a closure made before a write, called after it"
  let table = build 5
  let before = \key -> Map.lookup key table
  let written = Map.insert 2 99 (Map.delete 3 table)
  log (show (before 2) <> " " <> show (before 3) <> " " <> show (Map.lookup 2 written) <> " " <> show (Map.lookup 3 written))
  log "-- closures kept in an array, called after the map was written"
  let readers = [ \key -> Map.member key table, \key -> Map.size table > key ]
  let emptied = Map.filter (_ > 100) table
  log (show (readers <#> \reader -> reader 4) <> " " <> show (Map.size emptied))
  log "-- a closure kept in each turn's state, called after later turns wrote the map"
  let turns = foldl turn { counts: Map.empty, probes: [] } [ 1, 2, 1, 3, 1 ]
  log (show (turns.probes <#> \probe -> probe 1) <> " " <> show (Map.lookup 1 turns.counts))
  log "-- a fold's step that closes over a map and writes it on every turn"
  log (show (Map.toUnfoldable (foldl (grow (build 3)) Map.empty [ 2, 5, 7 ]) :: Array _))

build :: Int -> Map Int Int
build size = foldl (\built key -> Map.insert key (key * key) built) Map.empty (Array.range 1 size)

turn :: { counts :: Map Int Int, probes :: Array (Int -> Int) } -> Int -> { counts :: Map Int Int, probes :: Array (Int -> Int) }
turn { counts, probes } key = do
  let probe = \asked -> Map.size counts * 10 + (if Map.member asked counts then 1 else 0)
  { counts: Map.insertWith (+) key 1 counts, probes: Array.snoc probes probe }

grow :: Map Int Int -> Map Int Int -> Int -> Map Int Int
grow base grown key = Map.insert key (Map.size (Map.insert key 0 base)) grown
