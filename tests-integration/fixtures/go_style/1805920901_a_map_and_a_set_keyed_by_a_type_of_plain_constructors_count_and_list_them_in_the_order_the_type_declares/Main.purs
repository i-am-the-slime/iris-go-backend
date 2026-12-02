module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Data.Set as Set
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)

data Outcome = Rejected | Accepted | Deferred | Abandoned

derive instance Eq Outcome
derive instance Ord Outcome

outcomeName :: Outcome -> String
outcomeName = case _ of
  Rejected -> "rejected"
  Accepted -> "accepted"
  Deferred -> "deferred"
  Abandoned -> "abandoned"

outcomeOf :: Int -> Outcome
outcomeOf n = case n `mod` 7 of
  0 -> Abandoned
  1 -> Deferred
  2 -> Deferred
  3 -> Accepted
  _ -> Rejected

type Tally = { counts :: Map Outcome Int, total :: Int }

record :: Tally -> Int -> Tally
record tally n = tally { counts = Map.insertWith (+) (outcomeOf n) 1 tally.counts, total = tally.total + n }

main :: Effect Unit
main = do
  let tally = foldl record { counts: Map.empty, total: 0 } (Array.range 1 1000)
  for_ [ Abandoned, Accepted, Deferred, Rejected ] \outcome ->
    log (outcomeName outcome <> ": " <> show (fromMaybe 0 (Map.lookup outcome tally.counts)))
  log ("in order: " <> show (map (\(outcome /\ count) -> outcomeName outcome <> "=" <> show count) (Map.toUnfoldable tally.counts :: Array (Outcome /\ Int))))
  let seen = Set.fromFoldable (map outcomeOf [ 7, 3, 3, 14 ])
  log ("seen: " <> show (map outcomeName (Set.toUnfoldable seen :: Array Outcome)))
  log ("deferred seen: " <> show (Set.member Deferred seen))
  let byPair = foldl (\pairs n -> Map.insertWith (+) ((n `mod` 3) /\ outcomeOf n) n pairs) (Map.empty :: Map (Int /\ Outcome) Int) (Array.range 1 30)
  log ("pairs: " <> show (map (\((group /\ outcome) /\ sum) -> show group <> "/" <> outcomeName outcome <> "=" <> show sum) (Map.toUnfoldable byPair :: Array ((Int /\ Outcome) /\ Int))))
  log ("total: " <> show tally.total)
