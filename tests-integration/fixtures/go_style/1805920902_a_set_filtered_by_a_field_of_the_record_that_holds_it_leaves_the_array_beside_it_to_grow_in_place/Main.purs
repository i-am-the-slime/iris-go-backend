module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)

type Simulation = { now :: Int, pending :: Array Int, running :: Set (Int /\ String), starts :: Array Int }

main :: Effect Unit
main = do
  let starts = run { now: 0, pending: Array.range 1 2000, running: Set.empty, starts: [] }
  log (show (Array.length starts) <> " " <> show (foldl (+) 0 starts))

run :: Simulation -> Array Int
run simulation = do
  let busy = startJobs simulation
  case Set.findMin busy.running of
    Nothing -> busy.starts
    Just (now /\ _) -> run (finishJobs busy { now = now })
  where
  startJobs sim = case Array.head sim.pending of
    Just job | Set.size sim.running < 4 -> startJobs sim
      { pending = Array.drop 1 sim.pending
      , running = Set.insert ((sim.now + job `mod` 7 + 1) /\ show job) sim.running
      , starts = Array.snoc sim.starts sim.now
      }
    _ -> sim
  finishJobs sim = do
    let finished = Set.filter (\(finish /\ _) -> finish == sim.now) sim.running
    sim { running = Set.difference sim.running finished }
