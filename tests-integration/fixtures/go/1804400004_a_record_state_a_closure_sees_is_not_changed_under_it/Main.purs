module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)

type Counter = { ticks :: Int, marks :: Array Int, last :: Int, label :: Int }

tick :: (Int -> Int) -> Counter -> Counter
tick weigh counter
  | counter.ticks > 100 = counter { label = counter.label - 1 }
  | weigh counter.ticks < 0 = counter { marks = Array.snoc counter.marks 0, label = counter.label + 1 }
  | Array.length counter.marks > 50 = counter { marks = [], ticks = counter.ticks + 1 }
  | otherwise = counter { ticks = counter.ticks + 1, marks = Array.snoc counter.marks (weigh counter.ticks), last = weigh 0 }

-- | The weighing closure reads the counter of the loop while `tick` updates it.
spin :: Int -> Counter -> Counter
spin n counter
  | n <= 0 = counter
  | otherwise = spin (n - 1) (tick (\offset -> counter.ticks * 10 + counter.label + offset) counter)

-- | A fold whose step closes over the state from before the fold.
replay :: Array Int -> Counter -> Counter
replay values start = foldl (\counter value -> tick (\offset -> value + start.ticks + offset) counter) start values

main :: Array String
main = [ show spun.marks, show replayed.marks, show replayed.last ]
  where
  spun = spin 3 { ticks: 0, marks: [], last: 0, label: 7 }
  replayed = replay [ 100, 200 ] spun
