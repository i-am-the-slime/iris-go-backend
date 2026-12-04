module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Effect.Console (log)

insertAndRead :: Int -> Int -> Map Int Int -> Map Int Int -> { changed :: Map Int Int, sizeSeen :: Int, valueSeen :: Int }
insertAndRead rounds key written read
  | rounds > 0 = insertAndRead (rounds - 1) key written read
  | otherwise = { changed: Map.insert key (key * 10) written, sizeSeen: Map.size read, valueSeen: fromMaybe (-1) (Map.lookup key read) }

main :: Effect Unit
main = do
  let original = foldl (\m i -> Map.insert i i m) Map.empty (Array.range 1 5)
  let alias = original
  let result = insertAndRead 3 9 original alias
  log (show result.sizeSeen)
  log (show result.valueSeen)
  log (show (Map.size result.changed))
