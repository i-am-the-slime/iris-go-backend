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

type LineItem = { sku :: Int, quantity :: Int }

data Event
  = Ordered (Array LineItem)
  | Restocked Int Int

apply :: Map Int Int -> Event -> Map Int Int
apply stock = case _ of
  Restocked sku quantity -> Map.insertWith (+) sku quantity stock
  Ordered items -> foldl (\levels item -> Map.insertWith (+) item.sku (negate item.quantity) levels) stock items

events :: Array Event
events = Array.range 1 300 <#> \n ->
  if n `mod` 4 == 0 then Restocked (n `mod` 11) (n `mod` 5 + 1)
  else Ordered (Array.range 0 (n `mod` 3) <#> \k -> { sku: (n + k) `mod` 11, quantity: k + 1 })

main :: Effect Unit
main = do
  let stock = foldl apply (Map.fromFoldable (Array.range 0 10 <#> \sku -> sku /\ 100)) events
  log (show (Map.toUnfoldable stock :: Array (Tuple Int Int)))
