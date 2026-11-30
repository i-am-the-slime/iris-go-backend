module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Map (Map)
import Data.Map as Map
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)

type Task = { id :: Int, title :: String, tags :: Array String, done :: Boolean }

main :: Effect Unit
main = do
  log "-- filtered and mapped"
  log (show (open board <#> _.title))
  log (show (tagged "home" board <#> _.id))
  log (show (Array.fromFoldable (Map.values board) <#> _.title))
  log (show (Array.fromFoldable (Map.keys board) # Array.filter (_ > 2)))
  log (show (Set.toUnfoldable labels # Array.filter (_ /= "b") :: Array String))
  log "-- kept and grown twice"
  let kept = open board
  let first = Array.snoc kept { id: 10, title: "first", tags: [], done: false }
  let second = Array.snoc kept { id: 11, title: "second", tags: [], done: true }
  log (show (kept <#> _.id) <> " " <> show (first <#> _.id) <> " " <> show (second <#> _.id))
  log "-- growing boards"
  for_ (Array.range 0 5) \count -> do
    let grown = Map.fromFoldable (Array.range 1 count <#> \id -> id /\ { id, title: "t" <> show id, tags: [ "home" ], done: id `mod` 2 == 0 })
    log (show count <> ": " <> show (open grown <#> _.id) <> " " <> show (Array.length (tagged "home" grown)))
  log "-- empty"
  log (show (open Map.empty <#> _.id))

open :: Map Int Task -> Array Task
open tasks = Array.fromFoldable (Map.values tasks) # Array.filter (not <<< _.done)

tagged :: String -> Map Int Task -> Array Task
tagged tag tasks = Array.fromFoldable (Map.values tasks) # Array.filter (\task -> Array.elem tag task.tags)

board :: Map Int Task
board = Map.fromFoldable
  [ 4 /\ { id: 4, title: "Paint fence", tags: [ "home" ], done: false }
  , 1 /\ { id: 1, title: "Buy milk", tags: [ "home", "shop" ], done: true }
  , 3 /\ { id: 3, title: "Write report", tags: [ "work" ], done: false }
  , 2 /\ { id: 2, title: "Call mum", tags: [], done: false }
  , 5 /\ { id: 5, title: "Fix sink", tags: [ "home" ], done: false }
  ]

labels :: Set String
labels = Set.fromFoldable [ "c", "a", "b", "d" ]
