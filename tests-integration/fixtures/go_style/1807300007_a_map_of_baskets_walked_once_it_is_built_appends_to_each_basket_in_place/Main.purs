module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, sum)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Effect.Console (log)

type Basket = { items :: Array Int, total :: Int }

main :: Effect Unit
main = do
  let baskets = foldl fill Map.empty (Array.range 1 40)
  let all = Array.fromFoldable (Map.values baskets)
  log (show (map _.items all))
  log ("total " <> show (sum (map _.total all)) <> " in " <> show (Map.size baskets) <> " baskets")
  where
  fill baskets i = do
    let key = i `mod` 6
    let basket = fromMaybe { items: [], total: 0 } (Map.lookup key baskets)
    Map.insert key (basket { items = Array.snoc basket.items i, total = basket.total + i }) baskets

