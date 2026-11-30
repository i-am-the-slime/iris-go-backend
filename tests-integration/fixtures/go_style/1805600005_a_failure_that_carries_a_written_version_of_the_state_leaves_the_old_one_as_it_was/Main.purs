module Main where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)

type Cache = { entries :: Map Int Int, rejected :: Int, largest :: Int }

data Rejection = TooLarge (Map Int Int) | Duplicate

remember :: Int -> Cache -> Either Rejection Cache
remember key cache
  | Map.member key cache.entries = Left Duplicate
  | otherwise = do
      let grown = Map.insert key (key * key) cache.entries
      if Map.size grown > 12 then Left (TooLarge grown) else Right cache { entries = grown }

keep :: Cache -> Int -> Cache
keep cache key = case remember key cache of
  Left (TooLarge tried) -> cache { rejected = cache.rejected + 1, largest = max cache.largest (Map.size tried) }
  Left Duplicate -> cache { rejected = cache.rejected + 1 }
  Right remembered -> remembered

summary :: Cache -> String
summary cache =
  show (Map.toUnfoldable cache.entries :: Array (Tuple Int Int)) <> " rejected " <> show cache.rejected
    <> " largest " <> show cache.largest

main :: Effect Unit
main = do
  let keys = map (\i -> (i * 7) `mod` 31) (Array.range 1 400)
  log (summary (foldl keep { entries: Map.empty, rejected: 0, largest: 0 } keys))
  let opened = { entries: Map.fromFoldable (map (\k -> Tuple k k) (Array.range 0 11)), rejected: 0, largest: 0 }
  let after = keep opened 20
  log (summary opened)
  log (summary after)
