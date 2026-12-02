module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Effect (Effect)
import Effect.Console (log)

type Simulation = { now :: Int, left :: Int, starts :: Array Int }

startJobs :: Simulation -> Simulation
startJobs simulation
  | simulation.left > 0 && Array.length simulation.starts < 4 * simulation.now + simulation.now `mod` 3 =
      startJobs simulation { left = simulation.left - 1, starts = Array.snoc simulation.starts simulation.now }
  | otherwise = simulation

schedule :: Int -> { makespan :: Int, starts :: Array Int }
schedule jobs = go { now: 0, left: jobs, starts: [] }
  where
  go simulation = do
    let busy = startJobs simulation
    if busy.left == 0 then { makespan: busy.now, starts: busy.starts }
    else go busy { now = busy.now + 1 }

appendRun :: Int -> Array Int -> Array Int
appendRun count values
  | count == 0 = values
  | otherwise = appendRun (count - 1) (Array.snoc values count)

main :: Effect Unit
main = do
  let scheduled = schedule 20000
  log (show scheduled.makespan <> " " <> show (Array.length scheduled.starts) <> " " <> show (foldl (+) 0 scheduled.starts))
  log (show (Array.take 5 scheduled.starts))
  let shared = appendRun 5 []
  let left = appendRun 2 shared
  let right = appendRun 3 shared
  log (show shared <> " " <> show left <> " " <> show right)
