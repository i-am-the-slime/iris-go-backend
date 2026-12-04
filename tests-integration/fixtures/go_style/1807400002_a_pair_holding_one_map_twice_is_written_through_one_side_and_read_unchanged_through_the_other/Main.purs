module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)

writeLeftReadRight :: Int -> Int -> Map Int Int /\ Map Int Int -> { changed :: Map Int Int, seen :: Int }
writeLeftReadRight rounds key (written /\ read)
  | rounds > 0 = writeLeftReadRight (rounds - 1) key (written /\ read)
  | otherwise = { changed: Map.insert key 100 written, seen: fromMaybe (-1) (Map.lookup key read) }

main :: Effect Unit
main = do
  let counts = foldl (\m i -> Map.insert i i m) Map.empty (Array.range 1 5)
  let result = writeLeftReadRight 3 3 (counts /\ counts)
  log (show result.seen)
  log (show (Map.lookup 3 result.changed))
  let others = foldl (\m i -> Map.insert i i m) Map.empty (Array.range 1 5)
  let pair = others /\ others
  let fromPair = writeLeftReadRight 3 4 pair
  log (show fromPair.seen)
  log (show (Map.lookup 4 fromPair.changed))
