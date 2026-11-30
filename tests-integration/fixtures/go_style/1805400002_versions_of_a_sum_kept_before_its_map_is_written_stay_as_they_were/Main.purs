module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)

data Machine = Idle (Map Int Int) | Running (Map Int Int) Int

step :: Machine -> Int -> Machine
step machine i = do
  let key = (i * 37) `mod` 101
  case machine of
    Idle m -> if i `mod` 3 == 0 then Running (Map.insert key i m) 1 else Idle (Map.insert key 0 m)
    Running m n
      | n > 4 -> Idle (Map.delete key m)
      | otherwise -> Running (Map.insert key n m) (n + 1)

describe :: Machine -> String
describe = case _ of
  Idle m -> "idle " <> show (Map.size m) <> " " <> show (Map.lookup 7 m)
  Running m n -> "running " <> show n <> " " <> show (Map.size m) <> " " <> show (Map.lookup 7 m)

run :: Machine -> Int -> Machine
run machine count = foldl step machine (Array.range 1 count)

sizeOf :: Machine -> Int
sizeOf = case _ of
  Idle m -> Map.size m
  Running m _ -> Map.size m

stepReading :: Machine -> Int -> Machine
stepReading machine i = case machine of
  Idle m -> do
    let next = Map.insert i i m
    Running next (sizeOf machine)
  Running m n -> Idle (Map.insert (i + 1000) n m)

main :: Effect Unit
main = do
  log "-- a machine kept before it runs on stays as it was"
  let before = run (Idle Map.empty) 40
  let after = run before 400
  log (describe before)
  log (describe after)
  log "-- two machines that share one map each run on their own version"
  let shared = Map.fromFoldable (Array.range 1 5 <#> \k -> k /\ k)
  let left = run (Idle shared) 300
  let right = run (Running shared 2) 30
  log (describe left)
  log (describe right)
  log (show (Map.size shared))
  log "-- a machine a closure keeps stays as it was while another version runs on"
  let kept = run (Idle Map.empty) 50
  let peek = \key -> case kept of
        Idle m -> Map.lookup key m
        Running m _ -> Map.lookup key m
  let ran = run kept 500
  log (show (peek 7) <> " " <> show (peek 30))
  log (describe ran)
  log "-- machines kept in an array and in a map stay as they were while one runs on"
  let start = run (Idle Map.empty) 20
  let saved = [ start, run start 3 ]
  let byName = Map.insert "start" start Map.empty
  let finished = run start 700
  log (show (saved <#> describe))
  log (show (map describe (Map.lookup "start" byName)))
  log (describe finished)
  log "-- a machine saved on every turn of a fold keeps the map it had then"
  let history = foldl (\{ current, trail } i -> { current: step current i, trail: Array.snoc trail current }) { current: Idle Map.empty, trail: [] } (Array.range 1 12)
  log (show (history.trail <#> describe))
  log (describe history.current)
  log "-- a machine kept in a record beside the version run on from it"
  let pair = { old: start, new: run start 300 }
  log (describe pair.new)
  log (describe pair.old)
  log "-- a machine read again after its map was written reads it as it was"
  log (describe (foldl stepReading (Idle Map.empty) (Array.range 1 10)))
  log "-- a map that may be missing, changed through a copy, stays as it was"
  let present = Just (Map.insert 7 1 Map.empty)
  let grown = map (Map.insert 8 2) present
  let again = case present of
        Just m -> Just (Map.insert 9 3 m)
        Nothing -> Nothing
  log (show (map Map.size present) <> " " <> show (map Map.size grown) <> " " <> show (map Map.size again))
