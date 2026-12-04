module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Effect.Console (log)

type Item = { lots :: Array Int }

writeFirstReadSecond :: Int -> Map Int Item -> Map Int Item -> { changed :: Map Int Item, seen :: Array Int }
writeFirstReadSecond n written read
  | n > 1000 = writeFirstReadSecond (n - 1) written read
  | otherwise = do
      let item = fromMaybe { lots: [ 0 ] } (Map.lookup 1 written)
      let changed = fromMaybe item.lots (Array.updateAt 0 n item.lots)
      { changed: Map.insert 1 (item { lots = changed }) written, seen: (fromMaybe { lots: [ 0 ] } (Map.lookup 1 read)).lots }

main :: Effect Unit
main = do
  let items = foldl (\m i -> Map.insert (i `mod` 3) { lots: [ i, i ] } m) Map.empty (Array.range 1 10)
  let result = writeFirstReadSecond 7 items items
  log (show result.seen)
  log (show (Map.toUnfoldable result.changed :: Array _))
