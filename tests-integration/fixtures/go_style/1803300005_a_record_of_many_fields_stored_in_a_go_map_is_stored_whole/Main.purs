module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Map (Map)
import Data.Map as Map
import Data.Tuple.Nested (type (/\))
import Effect (Effect)
import Effect.Console (log)

type Spot = { x :: Int, y :: Int, width :: Int, height :: Int, placed :: Boolean }

main :: Effect Unit
main = do
  log "-- every key gets the same spot, built of values that mention no key"
  logSpots (foldl (\spots key -> Map.insert key { x: 10, y: 0, width: 1, height: 2, placed: false } spots) Map.empty (Array.range 3 5))
  log "-- every key gets a spot placed by its index"
  logSpots (foldlWithIndex (\index spots key -> Map.insert key { x: index * 16, y: 30, width: 1, height: 2, placed: true } spots) Map.empty [ 7, 2, 9 ])

logSpots :: Map Int Spot -> Effect Unit
logSpots spots = log (show (Map.toUnfoldable spots :: Array (Int /\ Spot)))
