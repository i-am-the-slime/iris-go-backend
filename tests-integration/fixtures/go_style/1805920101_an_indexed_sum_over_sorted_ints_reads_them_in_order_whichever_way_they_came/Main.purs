module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.FoldableWithIndex (foldlWithIndex)
import Effect (Effect)
import Effect.Console (log)

weighted :: Array Int -> Int
weighted = foldlWithIndex (\index total value -> total + (1 + index `mod` 2) * value) 0

positioned :: Array Int -> Int
positioned = foldlWithIndex (\index total value -> total + index * value) 0

main :: Effect Unit
main = do
  let lengths = [ 0, 1, 2, 7, 8, 9, 16, 63, 64, 65, 130 ]
  let descending n = Array.range n 1
  let ascending n = Array.range 1 n
  let shuffled n = Array.range 1 n <#> \i -> (i * 37) `mod` (n + 3)
  let withDuplicates n = Array.range 1 n <#> \i -> (n - i) / 3
  for_ lengths \n -> log (show n <> ": " <> show
    [ weighted (Array.sort (descending n))
    , weighted (Array.sort (ascending n))
    , weighted (Array.sort (shuffled n))
    , weighted (Array.sort (withDuplicates n))
    , positioned (Array.sort (descending n))
    , positioned (Array.sort (shuffled n))
    ])
