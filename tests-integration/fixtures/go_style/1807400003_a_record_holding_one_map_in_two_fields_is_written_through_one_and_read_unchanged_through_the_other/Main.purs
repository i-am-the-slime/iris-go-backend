module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Effect.Console (log)

writeOneReadOther :: Int -> Int -> { one :: Map Int Int, other :: Map Int Int } -> { changed :: Map Int Int, seen :: Int }
writeOneReadOther rounds key maps
  | rounds > 0 = writeOneReadOther (rounds - 1) key maps
  | otherwise = { changed: Map.insert key 100 maps.one, seen: fromMaybe (-1) (Map.lookup key maps.other) }

main :: Effect Unit
main = do
  let counts = foldl (\m i -> Map.insert i i m) Map.empty (Array.range 1 5)
  let result = writeOneReadOther 3 3 { one: counts, other: counts }
  log (show result.seen)
  log (show (Map.lookup 3 result.changed))
