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

main :: Effect Unit
main = do
  let items /\ seen = foldl step (Map.empty /\ []) (Array.range 1 10)
  log (show (listed items))
  log (show seen)
  where
  step (items /\ seen) i = case twice items of
    mine /\ theirs -> do
      let sku = i `mod` 3
      let lots = fromMaybe [ 0, 0 ] (Map.lookup sku mine)
      let changed = fromMaybe lots (Array.updateAt (i `mod` 2) i lots)
      Map.insert sku changed mine /\ Array.snoc seen (fromMaybe [] (Map.lookup sku theirs))

twice :: forall a. a -> a /\ a
twice value = value /\ value

listed :: Map Int (Array Int) -> Array (Tuple Int (Array Int))
listed items = Map.toUnfoldable (map identity items)
