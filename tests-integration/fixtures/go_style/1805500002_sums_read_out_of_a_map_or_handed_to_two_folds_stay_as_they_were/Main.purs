module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)

data Machine = Idle (Map Int Int) | Running (Map Int Int) Int

bump :: Int -> Machine -> Machine
bump i = case _ of
  Idle m -> Running (Map.insert (i `mod` 7) i m) 1
  Running m n -> if n > 2 then Idle (Map.delete (i `mod` 7) m) else Running (Map.insert (i `mod` 5) n m) (n + 1)

grow :: Map Int Machine -> Int -> Map Int Machine
grow machines i = Map.alter (\current -> Just (bumpOr current)) (i `mod` 4) machines
  where
  bumpOr = case _ of
    Nothing -> Idle (Map.singleton i i)
    Just machine -> bump i machine

sizeOf :: Machine -> Int
sizeOf = case _ of
  Idle m -> Map.size m
  Running m _ -> Map.size m

report :: Int -> Map Int Machine -> String
report key machines = case Map.lookup key machines of
  Just (Idle m) -> "idle " <> show (Map.size m) <> " " <> show (Map.lookup 3 m)
  Just (Running m n) -> "running " <> show n <> " " <> show (Map.size m) <> " " <> show (Map.lookup 3 m)
  Nothing -> "none"

run :: Map Int Machine -> Int -> Int -> Map Int Machine
run machines from to = foldl grow machines (Array.range from to)

describe :: Machine -> String
describe = case _ of
  Idle m -> "idle " <> show (Map.size m)
  Running m n -> "running " <> show n <> " " <> show (Map.size m)

main :: Effect Unit
main = do
  log "-- a machine read out of a map stays as it was while the map runs on"
  let machines = run Map.empty 1 50
  log (case Map.lookup 1 machines of
    Just (Idle m) -> do
      let later = run machines 51 400
      show (Map.size m) <> " " <> report 1 later
    Just (Running m _) -> do
      let later = run machines 51 400
      show (Map.size m) <> " " <> report 1 later
    Nothing -> "none")
  log "-- a machine read out of a map and kept by a closure stays as it was"
  let kept = run Map.empty 1 50
  let peekKept = case Map.lookup 1 kept of
        Just (Idle m) -> \k -> Map.lookup k m
        Just (Running m _) -> \k -> Map.lookup k m
        Nothing -> \_ -> Nothing
  let laterKept = run kept 51 400
  log (show (peekKept 1) <> " " <> show (peekKept 5) <> " " <> report 1 laterKept)
  log "-- a machine read out of a map and written leaves the map as it was"
  let written = run Map.empty 1 50
  let grown = case Map.lookup 1 written of
        Just (Idle m) -> Map.size (Map.insert 99 0 m)
        Just (Running m _) -> Map.size (Map.insert 99 0 m)
        Nothing -> 0
  log (show grown <> " " <> report 1 written)
  log (report 1 (run written 51 60))
  log "-- versions of a machine handed to two folds and read after both"
  let start = bump 3 (bump 2 (Idle Map.empty))
  log (describe start)
  let halfway = foldl (\machine i -> bump i machine) start (Array.range 1 100)
  let final = foldl (\machine i -> bump i machine) halfway (Array.range 101 200)
  log (describe final)
  log (describe halfway)
  log (describe start)
  log "-- a machine returned beside the version it came from"
  let pairUp = \first second -> Tuple first second
  let step machine i = case machine of
        Idle m -> pairUp (Idle (Map.insert i i m)) machine
        _ -> pairUp (bump i machine) machine
  let Tuple next previous = foldl (\(Tuple current _) i -> step current i) (Tuple (Idle Map.empty) (Idle Map.empty)) (Array.range 1 30)
  log (describe next <> " " <> describe previous)
  log "-- a machine that each round of a loop runs on from stays as it was"
  let base = foldl (\machine i -> bump i machine) (Idle Map.empty) (Array.range 1 10)
  let results = Array.range 1 5 <#> \round -> describe (foldl (\machine i -> bump (i * round) machine) base (Array.range 1 20))
  log (show results)
  log (describe base)
