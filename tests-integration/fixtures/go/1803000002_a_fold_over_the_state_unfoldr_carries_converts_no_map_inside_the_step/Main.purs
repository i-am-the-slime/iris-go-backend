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

type Waiting = { ready :: Set Int, waitingOn :: Map Int Int }

main :: Int
main = Array.length (unfoldr finishNext { ready: Set.singleton 0, waitingOn: Map.fromFoldable (Array.range 1 (taskCount - 1) <#> \task -> task /\ 1) })

taskCount :: Int
taskCount = 6

finishNext :: Waiting -> Maybe (Int /\ Waiting)
finishNext state = Set.findMin state.ready <#> \task ->
  task /\ foldl release state { ready = Set.delete task state.ready } (dependents task)

dependents :: Int -> Array Int
dependents task = if task + 1 < taskCount then [ task + 1 ] else []

release :: Waiting -> Int -> Waiting
release state dependent = case Map.lookup dependent state.waitingOn of
  Just 1 -> state { waitingOn = Map.delete dependent state.waitingOn, ready = Set.insert dependent state.ready }
  Just count -> state { waitingOn = Map.insert dependent (count - 1) state.waitingOn }
  Nothing -> state
