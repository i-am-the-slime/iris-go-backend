module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, minimumBy)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Ord (comparing)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)

type Job = { id :: Int, priority :: Int, tenant :: Int }

type Found = { position :: Int, value :: Int }

main :: Effect Unit
main = do
  let queues = map queueOf (Array.range 0 4)
  -- Every queue's first entry, each its own value, kept side by side.
  let heads = map Map.findMin queues
  log (show (map (map _.value) heads))
  log (show (map _.id (minimumBy (comparing _.priority) (Array.mapMaybe (map _.value) heads))))
  log (show (foldl (\total queue -> total + headPriority queue) 0 (Array.replicate 1000 (queueOf 3))))
  log (show (map firstAbove [ 0, 25, 49, 1000 ]))
  log (show (Array.mapMaybe firstAbove [ 3, 7 ]))

queueOf :: Int -> Map Int Job
queueOf tenant = Map.fromFoldable (map (\id -> (id * 7 + tenant) `mod` 11 /\ { id, priority: id `mod` 3, tenant }) (Array.range tenant (tenant + 5)))

headPriority :: Map Int Job -> Int
headPriority queue = case Map.findMin queue of
  Just { value } -> value.priority
  Nothing -> 0

-- | A loop that returns a record from one of two places.
firstAbove :: Int -> Maybe Found
firstAbove bound = go 0
  where
  values = [ 4, 9, 16, 25, 36, 49 ]
  go position = case Array.index values position of
    Nothing -> Nothing
    Just value
      | value > bound && value `mod` 2 == 0 -> Just { position, value }
      | value > bound -> Just { position, value: negate value }
      | otherwise -> go (position + 1)
