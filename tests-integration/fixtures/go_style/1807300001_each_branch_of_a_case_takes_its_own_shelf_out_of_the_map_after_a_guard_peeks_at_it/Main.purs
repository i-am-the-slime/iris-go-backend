module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Data.Tuple (Tuple)
import Effect (Effect)
import Effect.Console (log)

type Shelf = { lots :: Array Int, units :: Int }

type Store = { shelves :: Map Int Shelf, refused :: Int }

data Event = Stock Int Int | Sell Int Int | Recount Int

main :: Effect Unit
main = do
  let store = foldl (\current i -> record (eventAt i) current) { shelves: Map.empty, refused: 0 } (Array.range 1 200)
  log ("refused: " <> show store.refused)
  log (show (listed store.shelves))

eventAt :: Int -> Event
eventAt i
  | i `mod` 3 == 0 = Sell (i `mod` 5) (i `mod` 4 + 1)
  | i `mod` 7 == 0 = Recount (i `mod` 5)
  | otherwise = Stock (i `mod` 5) i

record :: Event -> Store -> Store
record event store = case event of
  Stock sku lot -> do
    let shelf = shelfOf sku
    put sku (shelf { lots = Array.snoc shelf.lots lot, units = shelf.units + 1 })
  Sell sku wanted
    | (shelfOf sku).units < wanted -> store { refused = store.refused + 1 }
    | otherwise -> do
        let shelf = shelfOf sku
        put sku (shelf { lots = Array.drop wanted shelf.lots, units = shelf.units - wanted })
  Recount sku -> do
    let shelf = shelfOf sku
    put sku (shelf { lots = map (_ + 1000) shelf.lots })
  where
  shelfOf sku = fromMaybe { lots: [], units: 0 } (Map.lookup sku store.shelves)
  put sku shelf = store { shelves = Map.insert sku shelf store.shelves }

listed :: Map Int Shelf -> Array (Tuple Int Shelf)
listed shelves = Map.toUnfoldable (map identity shelves)
