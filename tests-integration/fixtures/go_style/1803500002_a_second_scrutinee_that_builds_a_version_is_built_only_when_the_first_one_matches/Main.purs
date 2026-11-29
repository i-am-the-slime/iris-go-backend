module Main where

import Prelude

import Data.Array as Array
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)

type Desk = { idle :: Set Int, urgent :: Map Int String, waiting :: Map Int String, served :: Array String }

main :: Effect Unit
main = do
  log "-- each idle clerk takes the next customer, urgent ones first"
  logDesk (assign opening)
  log "-- with no clerk idle the queues are left as they were"
  let busy = opening { idle = Set.empty }
  logDesk (assign busy)
  log "-- with no customer waiting the clerks stay idle"
  logDesk (assign opening { urgent = Map.empty, waiting = Map.empty })
  log "-- the desk before assigning is still the one it was"
  logDesk opening
  log "-- a later clerk arriving takes the rest"
  logDesk (assign (assign opening) { idle = Set.fromFoldable [ 7, 8, 9 ] })
  where
  opening =
    { idle: Set.fromFoldable [ 3, 1 ]
    , urgent: Map.fromFoldable [ 5 /\ "Uma" ]
    , waiting: Map.fromFoldable [ 2 /\ "Wes", 4 /\ "Val", 6 /\ "Ann" ]
    , served: []
    }

assign :: Desk -> Desk
assign desk = case Set.findMin desk.idle, next desk of
  Just clerk, Just (customer /\ rest) -> assign rest { idle = Set.delete clerk rest.idle, served = Array.snoc rest.served (show clerk <> ":" <> customer) }
  _, _ -> desk

next :: Desk -> Maybe (String /\ Desk)
next desk = case Map.findMin desk.urgent, Map.findMin desk.waiting of
  Just urgent, _ -> Just (urgent.value /\ desk { urgent = Map.delete urgent.key desk.urgent })
  Nothing, Just waiting -> Just (waiting.value /\ desk { waiting = Map.delete waiting.key desk.waiting })
  Nothing, Nothing -> Nothing

logDesk :: Desk -> Effect Unit
logDesk desk = log
  ( "idle " <> show (Set.toUnfoldable desk.idle :: Array _)
      <> " urgent " <> show (Map.size desk.urgent)
      <> " waiting " <> show (Map.values desk.waiting # Array.fromFoldable)
      <> " served " <> show desk.served
  )
