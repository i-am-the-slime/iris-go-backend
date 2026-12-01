module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.FoldableWithIndex (foldlWithIndex)
import Effect (Effect)
import Effect.Console (log)

weighted :: Array Int -> Int
weighted = foldlWithIndex (\index total value -> total + (1 + index `mod` 2) * value + index `mod` 4) 0

main :: Effect Unit
main = do
  let parts = map (\n -> Array.range (n * 3) (n * 5)) [1, 7, 0, 4, 12, 3]
  log (show (weighted (Array.concat parts)) <> " " <> show (weighted (Array.concat (Array.reverse parts))))
  log (show (map (\n -> weighted (Array.range 1 n <> Array.range 100 (100 + 2 * n))) [0, 1, 5, 8, 13, 21]))
  log (show (foldl (+) 0 (Array.concat parts)))
