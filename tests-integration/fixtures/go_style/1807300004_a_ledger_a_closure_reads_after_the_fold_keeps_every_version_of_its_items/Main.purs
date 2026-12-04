module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (fromMaybe, maybe)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)

type Ledger = { items :: Map Int (Array Int), count :: Int }

main :: Effect Unit
main = do
  let ledger /\ readers = foldl step ({ items: Map.empty, count: 0 } /\ []) (Array.range 1 8)
  log (show ledger.count)
  log (show (map (\read -> read 0 <> read 1) readers))
  where
  step (ledger /\ readers) i = do
    let sku = i `mod` 2
    let lots = fromMaybe [ 0, 0 ] (Map.lookup sku ledger.items)
    let changed = fromMaybe lots (Array.updateAt (i `mod` 2) i lots)
    let reader key = maybe [] identity (Map.lookup key ledger.items)
    ledger { items = Map.insert sku changed ledger.items, count = ledger.count + 1 } /\ Array.snoc readers reader
