module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (fromMaybe)

-- | Adds each number to the slot it falls in, with enough to it that it stays a function.
counted :: Array Int -> Int -> Array Int
counted counts n
  | n `mod` 5 == 0 = counts
  | n `mod` 3 == 0 = fromMaybe counts (Array.modifyAt 0 (_ + n) counts)
  | otherwise = fromMaybe counts (Array.modifyAt (n `mod` 2 + 1) (_ + n) counts)

main :: Array String
main = do
  let start = Array.replicate 3 0
  let first = foldl counted start (Array.range 1 10)
  let second = foldl counted first (Array.range 11 20)
  [ show first, show second, show start ]
