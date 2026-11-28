module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple.Nested (type (/\), (/\))
import Data.Unfoldable (unfoldr)
import Effect (Effect)
import Effect.Console (log)

type Waiting = { ready :: Set Int, waitingOn :: Map Int Int }

main :: Effect Unit
main = do
  log "-- unfoldr carries a ready set and in-degrees, and each step folds over the dependents it releases"
  let order = unfoldr finishNext (chain taskCount)
  log (show (Array.length order) <> " " <> show (Array.last order))
  log "-- a recursive loop carries them, and each round folds over the dependents it releases"
  log (show (drain (chain taskCount) 0))

taskCount :: Int
taskCount = 100000

chain :: Int -> Waiting
chain count = { ready: Set.singleton 0, waitingOn: Map.fromFoldable (Array.range 1 (count - 1) <#> \task -> task /\ 1) }

finishNext :: Waiting -> Maybe (Int /\ Waiting)
finishNext state = Set.findMin state.ready <#> \task ->
  task /\ foldl release state { ready = Set.delete task state.ready } (dependents task)

drain :: Waiting -> Int -> Int
drain state finished = case Set.findMin state.ready of
  Nothing -> finished
  Just task -> drain (foldl release state { ready = Set.delete task state.ready } (dependents task)) (finished + 1)

dependents :: Int -> Array Int
dependents task = if task + 1 < taskCount then [ task + 1 ] else []

release :: Waiting -> Int -> Waiting
release state dependent = case Map.lookup dependent state.waitingOn of
  Just 1 -> state { waitingOn = Map.delete dependent state.waitingOn, ready = Set.insert dependent state.ready }
  Just count -> state { waitingOn = Map.insert dependent (count - 1) state.waitingOn }
  Nothing -> state
