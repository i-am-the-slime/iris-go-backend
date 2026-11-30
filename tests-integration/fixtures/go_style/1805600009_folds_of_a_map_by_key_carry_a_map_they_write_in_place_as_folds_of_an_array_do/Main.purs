module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, foldr)
import Data.FoldableWithIndex (foldMapWithIndex, foldlWithIndex, foldrWithIndex)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)

type Store = { shelves :: Map Int Int, orders :: Map Int Int, shipped :: Map Int Int }

ship :: Store -> Store
ship store = store
  { shelves = foldlWithIndex takeFromShelf store.shelves store.orders
  , orders = Map.empty
  , shipped = foldrWithIndex (\sku quantity shipped -> Map.insertWith (+) sku quantity shipped) store.shipped store.orders
  }
  where
  takeFromShelf sku shelves quantity = Map.update (\held -> if held > quantity then Just (held - quantity) else Nothing) sku shelves

order :: Store -> Int -> Store
order store i
  | i `mod` 10 == 0 = ship store
  | otherwise = store { orders = Map.insertWith (+) ((i * 7) `mod` 23) (i `mod` 3 + 1) store.orders }

restock :: Map Int Int -> Map Int Int -> Map Int Int
restock deliveries shelves = foldl (\held quantity -> Map.insertWith (+) (quantity `mod` 23) quantity held) shelves deliveries

shelvesFrom :: Array Int -> Map Int Int
shelvesFrom skus = Map.fromFoldable (map (\sku -> Tuple sku 40) skus)

counted :: Map Int Int -> Map Int Int -> Map Int Int
counted from into = foldr (\quantity seen -> Map.insertWith (+) quantity 1 seen) into from

summary :: Store -> String
summary store = Array.intercalate "\n"
  [ "  shelves " <> show (Map.toUnfoldable store.shelves :: Array (Tuple Int Int))
  , "  orders " <> show (Map.size store.orders)
  , "  shipped " <> show (Map.toUnfoldable store.shipped :: Array (Tuple Int Int))
  , "  listed " <> show (foldMapWithIndex (\sku quantity -> [ sku * 100 + quantity ]) store.orders)
  ]

main :: Effect Unit
main = do
  let opened = { shelves: foldl (\shelves sku -> Map.insert sku 400 shelves) Map.empty (Array.range 0 22), orders: Map.empty, shipped: Map.empty }
  let store = foldl order opened (Array.range 1 2003)
  log "-- shipped by folds of the orders"
  log (summary store)
  log "-- restocked by a fold of a map of deliveries"
  let deliveries = foldl (\due i -> Map.insert i (i * 3) due) Map.empty (Array.range 1 30)
  let shelves = foldl (\held sku -> Map.insert sku sku held) Map.empty (Array.range 0 22)
  log (show (Map.toUnfoldable (restock deliveries shelves) :: Array (Tuple Int Int)))
  log "-- counted from a tree into a map that is written"
  let fromTree = counted (shelvesFrom (Array.range 1 9)) (Map.singleton 40 0)
  log (show (Map.toUnfoldable (Map.insert 0 0 fromTree) :: Array (Tuple Int Int)))
