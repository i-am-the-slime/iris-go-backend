module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)

data Machine = Idle (Map Int Int) | Running (Map Int Int) Int | Halted

step :: Machine -> Int -> Machine
step machine i = do
  let key = (i * 37) `mod` 101
  case machine of
    Idle m -> if i `mod` 3 == 0 then Running (Map.insert key i m) 1 else Idle (Map.insert key 0 m)
    Running m n
      | n > 4 -> Idle (Map.delete key m)
      | otherwise -> Running (Map.insert key n m) (n + 1)
    Halted -> Halted

describe :: Machine -> String
describe = case _ of
  Idle m -> "idle " <> show (Map.size m) <> " " <> show (Map.lookup 7 m)
  Running m n -> "running " <> show n <> " " <> show (Map.size m) <> " " <> show (Map.lookup 7 m)
  Halted -> "halted"

data Phase = Collecting { seen :: Map Int Int, count :: Int } | Done Int

collect :: Phase -> Int -> Phase
collect phase i = case phase of
  Collecting { seen, count }
    | count >= 500 -> Done (Map.size seen)
    | otherwise -> Collecting { seen: Map.insertWith (+) (i `mod` 17) 1 seen, count: count + 1 }
  Done n -> Done n

describePhase :: Phase -> String
describePhase = case _ of
  Collecting { seen, count } -> "collecting " <> show count <> " " <> show (Map.lookup 3 seen)
  Done n -> "done " <> show n

remember :: Maybe (Map Int Int) -> Int -> Maybe (Map Int Int)
remember current i = do
  let key = (i * 13) `mod` 29
  case current of
    Nothing -> Just (Map.singleton key i)
    Just m
      | i `mod` 97 == 0 -> Nothing
      | otherwise -> Just (Map.insert key i m)

main :: Effect Unit
main = do
  log "-- a machine whose states hold a map writes it on from state to state"
  log (describe (foldl step (Idle Map.empty) (Array.range 1 1000)))
  log (describe (foldl step (Idle Map.empty) (Array.range 1 1001)))
  log "-- a phase that holds a record of a map collects into it until it is done"
  log (describePhase (foldl collect (Collecting { seen: Map.empty, count: 0 }) (Array.range 1 300)))
  log (describePhase (foldl collect (Collecting { seen: Map.empty, count: 0 }) (Array.range 1 3000)))
  log "-- a map that may be missing starts again whenever it is dropped"
  let remembered = foldl remember Nothing (Array.range 1 1000)
  log (show (map Map.size remembered) <> " " <> show (remembered >>= Map.lookup 5))
