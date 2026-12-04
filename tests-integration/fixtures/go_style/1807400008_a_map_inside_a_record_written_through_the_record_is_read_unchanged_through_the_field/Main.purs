module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Effect.Console (log)

type State = { label :: String, counts :: Map Int Int }

bumpAndRead :: Int -> Int -> State -> Map Int Int -> { changed :: State, seen :: Int }
bumpAndRead rounds key state read
  | rounds > 0 = bumpAndRead (rounds - 1) key state read
  | otherwise = { changed: state { counts = Map.insert key 100 state.counts }, seen: fromMaybe (-1) (Map.lookup key read) }

main :: Effect Unit
main = do
  let state = { label: "s", counts: foldl (\m i -> Map.insert i i m) Map.empty (Array.range 1 5) }
  let result = bumpAndRead 3 1 state state.counts
  log (show result.seen)
  log (show (Map.lookup 1 result.changed.counts))
