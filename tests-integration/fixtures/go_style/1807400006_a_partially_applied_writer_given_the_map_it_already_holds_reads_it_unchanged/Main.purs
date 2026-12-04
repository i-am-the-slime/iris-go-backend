module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Effect.Console (log)

insertAndRead :: Int -> Int -> Map Int Int -> Map Int Int -> { changed :: Map Int Int, seen :: Int }
insertAndRead rounds key written read
  | rounds > 0 = insertAndRead (rounds - 1) key written read
  | otherwise = { changed: Map.insert key 100 written, seen: fromMaybe (-1) (Map.lookup key read) }

main :: Effect Unit
main = do
  let counts = foldl (\m i -> Map.insert i i m) Map.empty (Array.range 1 5)
  let insertIntoCounts = insertAndRead 3 2 counts
  let result = insertIntoCounts counts
  log (show result.seen)
  log (show (Map.lookup 2 result.changed))
  let others = foldl (\m i -> Map.insert i i m) Map.empty (Array.range 1 5)
  let readOthers = \written -> insertAndRead 3 4 written others
  let other = readOthers others
  log (show other.seen)
  log (show (Map.lookup 4 other.changed))
