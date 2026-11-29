module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, sum)
import Data.Map (Map)
import Data.Map as Map

main :: Array Int
main = do
  let built = foldl step Map.empty (Array.range 1 1000)
  [ sum built, Map.size built, sum (Map.filter (_ > 500) built) ]

step :: Map Int Int -> Int -> Map Int Int
step table index
  | index `mod` 100 == 0 = Map.filter (\value -> value `mod` 3 /= 0) table
  | index `mod` 70 == 0 = table <#> (_ + 1)
  | otherwise = Map.insert ((index * 37) `mod` 101) index table
