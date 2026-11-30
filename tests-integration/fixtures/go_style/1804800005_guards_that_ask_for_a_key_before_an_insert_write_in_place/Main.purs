module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  log "-- members and lookups in guards come before the insert they guard"
  let final = foldl register Map.empty (Array.range 1 30 <#> \n -> (n * 7) `mod` 11)
  log (show (Map.toUnfoldable final :: Array _))
  log (show (foldl dedupe { seen: Map.empty, firsts: [] } [ 3, 1, 3, 4, 1, 5, 9, 2, 6, 5, 3, 5 ]).firsts)

register :: Map Int Int -> Int -> Map Int Int
register table key
  | Map.member key table, Just count <- Map.lookup key table, count > 2 = Map.delete key table
  | Map.member key table = Map.insert key (Map.size table) table
  | Map.size table < 6 = Map.insert key 1 table
  | otherwise = table

dedupe :: { seen :: Map Int Unit, firsts :: Array Int } -> Int -> { seen :: Map Int Unit, firsts :: Array Int }
dedupe state n
  | Map.member n state.seen = state
  | otherwise = state { seen = Map.insert n unit state.seen, firsts = Array.snoc state.firsts n }
