module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Tuple (Tuple)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)

type Ledger = { stock :: Map Int Int, moves :: Int }

main :: Effect Unit
main = do
  let ledger /\ _ = foldl step ({ stock: Map.empty, moves: 0 } /\ 1) (Array.range 1 20)
  log ("moves: " <> show ledger.moves)
  log ("stock: " <> show (tenfold ledger.stock))
  where
  step (ledger /\ seed) n = record ((n * seed) `mod` 7) ledger /\ (seed + 2)

record :: Int -> Ledger -> Ledger
record sku ledger = ledger { stock = Map.insertWith (+) sku 1 ledger.stock, moves = ledger.moves + 1 }

tenfold :: Map Int Int -> Array (Tuple Int Int)
tenfold stock = Map.toUnfoldable (map (_ * 10) stock)
