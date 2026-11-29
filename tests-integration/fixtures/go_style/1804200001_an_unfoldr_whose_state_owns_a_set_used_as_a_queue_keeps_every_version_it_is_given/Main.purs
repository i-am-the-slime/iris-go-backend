module Main where

import Prelude

import Data.Array as Array
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple.Nested (type (/\), (/\))
import Data.Unfoldable (unfoldr)
import Effect (Effect)
import Effect.Console (logShow)

type Queue = { waiting :: Set Int, waitingOn :: Map Int Int, time :: Int }

main :: Effect Unit
main = do
  let start = { waiting: Set.fromFoldable [ 9, 4, 1 ], waitingOn: Map.fromFoldable [ 2 /\ 1, 3 /\ 2, 5 /\ 1, 6 /\ 1 ], time: 0 }
  let order = unfoldr next start :: Array (Int /\ Int)
  let again = unfoldr next start :: Array (Int /\ Int)
  logShow order
  logShow (order == again)
  logShow (Set.toUnfoldable start.waiting :: Array Int)
  logShow (Map.toUnfoldable start.waitingOn :: Array (Int /\ Int))
  logShow (unfoldr peeking start :: Array Int)

-- | Takes the least waiting task and releases the tasks that wait on it.
next :: Queue -> Maybe ((Int /\ Int) /\ Queue)
next queue = Set.findMin queue.waiting <#> \task ->
  (task /\ queue.time) /\ Array.foldl release queue { waiting = Set.delete task queue.waiting, time = queue.time + task } (dependents task)

release :: Queue -> Int -> Queue
release queue dependent = case Map.lookup dependent queue.waitingOn of
  Just 1 -> queue { waitingOn = Map.delete dependent queue.waitingOn, waiting = Set.insert dependent queue.waiting }
  Just count -> queue { waitingOn = Map.insert dependent (count - 1) queue.waitingOn }
  Nothing -> queue

dependents :: Int -> Array Int
dependents task = Array.filter (_ < 8) [ task + 1, task + 2 ]

-- | A step that reads the queue it was given after it made the next one.
peeking :: Queue -> Maybe (Int /\ Queue)
peeking queue = case Set.findMin queue.waiting of
  Nothing -> Nothing
  Just task -> do
    let taken = queue { waiting = Set.delete task queue.waiting }
    Just ((Set.size queue.waiting * 10 + fromMaybe 0 (Set.findMax queue.waiting)) /\ taken)
