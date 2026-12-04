module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Data.Tuple (Tuple)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)

type Ledger = { items :: Map Int (Array Int), count :: Int }

main :: Effect Unit
main = do
  let ledger /\ history = foldl step ({ items: Map.empty, count: 0 } /\ []) (Array.range 1 12)
  log (show (listed ledger.items))
  log (show history)
  where
  step (ledger /\ history) i = do
    let sku = i `mod` 3
    let lots = fromMaybe [ 0, 0, 0 ] (Map.lookup sku ledger.items)
    let changed = fromMaybe lots (Array.updateAt (i `mod` 3) i lots)
    ledger { items = Map.insert sku changed ledger.items, count = ledger.count + 1 } /\ Array.snoc history lots

listed :: Map Int (Array Int) -> Array (Tuple Int (Array Int))
listed items = Map.toUnfoldable (map identity items)
