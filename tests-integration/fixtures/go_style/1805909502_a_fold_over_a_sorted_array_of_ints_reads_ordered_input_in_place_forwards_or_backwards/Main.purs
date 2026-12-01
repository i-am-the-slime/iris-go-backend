module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, sum)
import Data.FoldableWithIndex (foldlWithIndex)
import Effect (Effect)
import Effect.Console (log)

weighted :: Array Int -> Int
weighted = foldlWithIndex (\index total value -> total + (index + 1) * value) 0

firstLast :: Array Int -> Int
firstLast xs = foldl (\total value -> (total * 31 + value) `mod` 1000003) 7 xs

main :: Effect Unit
main = do
  let ascending = Array.range 1 20
  let descending = Array.range 20 1
  let mixed = [5, 3, 9, 1, 7, 3, 8, 2, 6, 4, 0, 11, 10]
  let level = [4, 4, 4, 4, 4, 4, 4, 4, 4, 4]
  let steps = [9, 9, 8, 8, 7, 7, 6, 6, 5, 5, 4]
  log (show (weighted (Array.sort ascending)))
  log (show (weighted (Array.sort descending)))
  log (show (weighted (Array.sort mixed)))
  log (show (weighted (Array.sort level)))
  log (show (firstLast (Array.sort steps)))
  log (show (firstLast (Array.sort descending)))
  log (show (sum (map (_ * 2) (Array.sort mixed))))
  log (show (sum (Array.filter (_ > 5) (Array.sort descending))))
  log (show (weighted (Array.sort ([] :: Array Int))))
  log (show (weighted (Array.sort [42])))
  log (show (Array.sort descending == ascending))
  log (show descending)
