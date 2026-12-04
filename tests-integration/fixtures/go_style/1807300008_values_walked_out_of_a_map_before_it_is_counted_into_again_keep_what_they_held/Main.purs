module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  let counts = foldl (count 0) Map.empty (Array.range 1 12)
  let before = Array.fromFoldable (Map.values counts)
  let after = foldl (count 1) counts (Array.range 1 12)
  log (show before)
  log (show (Array.fromFoldable (Map.values after)))
  where
  count slot counts i = do
    let key = i `mod` 3
    let slots = fromMaybe [ 0, 0 ] (Map.lookup key counts)
    Map.insert key (fromMaybe slots (Array.modifyAt slot (_ + i) slots)) counts
