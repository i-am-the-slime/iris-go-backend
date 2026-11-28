module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested (type (/\), (/\))

main :: { weighted :: Array (Int /\ Int), bound :: Int, capped :: Array (Int /\ Int), seeded :: Int }
main = do
  let squares = Array.range 1 1000 <#> \square -> (square * square) `mod` 97
  let countByTwo = countBy 2
  let limits = Map.fromFoldable (Array.range 1 10 <#> \square -> square /\ square)
  { weighted: Map.toUnfoldable (foldl (countBy 3) Map.empty squares)
  , bound: Map.size (foldl countByTwo Map.empty squares)
  , capped: Map.toUnfoldable (foldl (countUpTo limits) Map.empty squares)
  , seeded: Map.size (foldl (countUpTo limits) (Map.singleton 0 1) squares)
  }

countBy :: Int -> Map Int Int -> Int -> Map Int Int
countBy weight counts square = case Map.lookup square counts of
  Just count
    | count >= 10 -> Map.insert square (count - weight * 2) counts
    | count >= 5 -> Map.insert square (count + weight * 2) counts
    | otherwise -> Map.insert square (count + weight) counts
  Nothing -> Map.insert square weight counts

countUpTo :: Map Int Int -> Map Int Int -> Int -> Map Int Int
countUpTo limits counts square = case Map.lookup square limits, Map.lookup square counts of
  Just limit, Just count
    | count >= limit -> Map.insert square (count + Map.size (Map.delete square limits)) counts
    | otherwise -> Map.insert square (count + 1) counts
  Just _, Nothing -> Map.insert square 1 counts
  Nothing, Just count -> Map.insert square (count + 2) counts
  Nothing, Nothing -> Map.insert square 2 counts
