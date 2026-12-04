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

type Item = { lots :: Array Int, units :: Int }

type Ledger = { items :: Map Int Item, count :: Int }

main :: Effect Unit
main = do
  let ledger /\ seed = foldl step ({ items: Map.empty, count: 0 } /\ 17) (Array.range 1 60)
  log ("seed " <> show seed <> ", " <> show ledger.count <> " receipts")
  log (show (listed ledger.items))
  where
  step (ledger /\ seed) _ = do
    let sku = seed `mod` 5
    let item = fromMaybe { lots: [], units: 0 } (Map.lookup sku ledger.items)
    let received = item { lots = Array.snoc item.lots seed, units = item.units + seed }
    ledger { items = Map.insert sku received ledger.items, count = ledger.count + 1 } /\ ((seed * 31 + 7) `mod` 101)

listed :: Map Int Item -> Array (Tuple Int Item)
listed items = Map.toUnfoldable (map identity items)
