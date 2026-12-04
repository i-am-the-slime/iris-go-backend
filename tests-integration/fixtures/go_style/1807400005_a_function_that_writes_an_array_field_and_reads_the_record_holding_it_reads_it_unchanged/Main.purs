module Main where

import Prelude

import Data.Array as Array
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)

type Basket = { name :: String, items :: Array Int }

overwriteItemsReadBasket :: Int -> Array Int -> Basket -> { changed :: Array Int, seen :: String }
overwriteItemsReadBasket rounds items basket
  | rounds > 0 = overwriteItemsReadBasket (rounds - 1) items basket
  | otherwise = { changed: Array.updateAtIndices [ 0 /\ 0 ] items, seen: show basket.items }

main :: Effect Unit
main = do
  let basket = { name: "fruit", items: Array.range 1 4 }
  let result = overwriteItemsReadBasket 3 basket.items basket
  log result.seen
  log (show result.changed)
