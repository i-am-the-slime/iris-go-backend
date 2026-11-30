module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  log "-- a group looked up before its map is written is read after the write"
  let final = foldl step { groups: Map.empty, log: [] } (Array.range 1 16)
  log (show final.log)
  log (show (groups final.groups))
  log "-- a group read out before a write of the map that holds it changes nothing in it"
  let altered = foldl alterStep { groups: Map.empty, log: [] } (Array.range 1 12)
  log (show altered.log)
  log (show (groups altered.groups))
  where
  groups table = (Map.toUnfoldable table :: Array _) <#> \(key /\ group) -> key /\ (Map.toUnfoldable group.members :: Array _) /\ group.tags

type Group = { members :: Map Int Int, tags :: Array Int }

type State = { groups :: Map Int Group, log :: Array String }

step :: State -> Int -> State
step state n = do
  let key = n `mod` 3
  case Map.lookup key state.groups of
    Just group -> do
      let grown = Map.insert key { members: Map.insert n (n * n) group.members, tags: Array.snoc group.tags n } state.groups
      state
        { groups = grown
        , log = Array.snoc state.log (show (Map.size group.members) <> ":" <> show group.tags <> " " <> show (Map.size state.groups))
        }
    Nothing -> state { groups = Map.insert key { members: Map.singleton n n, tags: [ n ] } state.groups }

alterStep :: State -> Int -> State
alterStep state n = do
  let key = n `mod` 2
  let before = Map.lookup key state.groups
  let grown = Map.alter (Just <<< grow) key state.groups
  state { groups = grown, log = Array.snoc state.log (show (map (\group -> (Map.toUnfoldable group.members :: Array _) /\ group.tags) before)) }
  where
  grow = case _ of
    Just group -> group { members = Map.insert n (n * 10) group.members, tags = Array.snoc group.tags n }
    Nothing -> { members: Map.singleton n n, tags: [ n ] }
