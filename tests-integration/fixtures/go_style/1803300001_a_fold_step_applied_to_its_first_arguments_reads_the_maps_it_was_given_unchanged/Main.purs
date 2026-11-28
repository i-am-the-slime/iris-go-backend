module Main where

import Prelude

import Data.Foldable (foldl, foldr)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  log "-- a step applied to its weight counts every item by that weight"
  logEntries (foldl (countBy 3) Map.empty items)
  logEntries (foldl (countBy 4) (Map.singleton "pear" 1) items)
  log "-- a step bound to a local before the folds that run it"
  let countByTwo = countBy 2
  logEntries (foldl countByTwo Map.empty items)
  logEntries (foldl countByTwo (Map.singleton "fig" 9) items)
  log "-- a step from the right, applied to its weight"
  logEntries (foldr (countFromRight 5) Map.empty items)
  logEntries (foldr (countFromRight 6) Map.empty items)
  log "-- a step applied to prices it only reads sees the same prices at every item"
  let prices = Map.fromFoldable [ "apple" /\ 7, "kiwi" /\ 4 ]
  logEntries (foldl (spend prices) Map.empty items)
  logEntries (foldl (spend prices) (Map.singleton "kiwi" 15) items)
  log "-- a step applied to prices it writes writes a copy at every item, never the prices"
  logEntries (foldl (spendWithFee prices) Map.empty items)
  logEntries (foldl (spendWithFee prices) Map.empty items)
  logEntries prices
  log "-- a fold over no items gives its seed"
  logEntries (foldl (countBy 3) Map.empty ([] :: Array String))
  logEntries (foldl (spend prices) (Map.singleton "fig" 1) ([] :: Array String))

items :: Array String
items = [ "apple", "kiwi", "kiwi", "plum", "apple", "kiwi", "kiwi", "kiwi", "kiwi" ]

countBy :: Int -> Map String Int -> String -> Map String Int
countBy weight counts item = case Map.lookup item counts of
  Just count
    | count >= 10 -> Map.insert item (count - weight * 2) counts
    | count >= 5 -> Map.insert item (count + weight * 2) counts
    | otherwise -> Map.insert item (count + weight) counts
  Nothing -> Map.insert item weight counts

countFromRight :: Int -> String -> Map String Int -> Map String Int
countFromRight weight item counts = case Map.lookup item counts of
  Just count
    | count >= 10 -> Map.insert item (count - weight * 2) counts
    | count >= 5 -> Map.insert item (count + weight * 2) counts
    | otherwise -> Map.insert item (count + weight) counts
  Nothing -> Map.insert item weight counts

spend :: Map String Int -> Map String Int -> String -> Map String Int
spend prices spent item = case Map.lookup item prices, Map.lookup item spent of
  Nothing, _ -> spent
  Just price, Just total
    | total + price > 20 -> Map.insert item 20 spent
    | otherwise -> Map.insert item (total + price) spent
  Just price, Nothing
    | price > 20 -> Map.insert item 20 spent
    | otherwise -> Map.insert item price spent

spendWithFee :: Map String Int -> Map String Int -> String -> Map String Int
spendWithFee prices spent item = do
  let charged = Map.insert "fee" 1 prices
  case Map.lookup item charged, Map.lookup item spent of
    Nothing, _ -> spent
    Just price, Just total
      | total + price > 20 -> Map.insert item (20 + Map.size charged) spent
      | otherwise -> Map.insert item (total + price + Map.size charged) spent
    Just price, Nothing
      | price > 20 -> Map.insert item (20 + Map.size charged) spent
      | otherwise -> Map.insert item (price + Map.size charged) spent

logEntries :: Map String Int -> Effect Unit
logEntries entries = log (show (Map.toUnfoldable entries :: Array (String /\ Int)))
