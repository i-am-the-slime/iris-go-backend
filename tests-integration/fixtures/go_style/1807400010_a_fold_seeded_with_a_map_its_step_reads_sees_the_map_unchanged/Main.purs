module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Effect.Console (log)

insertSeedSizes :: Int -> Map Int Int -> Map Int Int
insertSeedSizes rounds seed
  | rounds > 0 = insertSeedSizes (rounds - 1) seed
  | otherwise = foldl (\counts key -> Map.insert key (Map.size seed * 100 + fromMaybe 0 (Map.lookup 1 seed)) counts) seed (Array.range 10 14)

main :: Effect Unit
main = do
  let counts = foldl (\m i -> Map.insert i i m) Map.empty (Array.range 1 5)
  log (show (Map.toUnfoldable (insertSeedSizes 3 counts) :: Array _))
