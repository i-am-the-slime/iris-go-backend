module Main where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple.Nested (type (/\), (/\))
import Data.Unfoldable (unfoldr)

type Queue = { waiting :: Set Int, time :: Int }

main :: Int
main = Array.length (unfoldr next { waiting: Set.fromFoldable (Array.range 1 20), time: 0 })

next :: Queue -> Maybe (Int /\ Queue)
next queue = Set.findMin queue.waiting <#> \task ->
  queue.time /\ queue { waiting = Set.delete task queue.waiting, time = queue.time + task }
