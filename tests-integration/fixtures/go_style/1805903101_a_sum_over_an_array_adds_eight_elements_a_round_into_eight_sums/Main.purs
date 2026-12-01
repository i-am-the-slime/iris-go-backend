module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.FoldableWithIndex (foldlWithIndex)
import Effect (Effect)
import Effect.Console (log)

weighted :: Array Int -> Int
weighted = foldlWithIndex (\index total value -> total + (1 + index `mod` 2) * value) 0

squares :: Array Int -> Int
squares = foldl (\total value -> total + value * value - 3) 0

shifted :: Array Int -> Int
shifted values = weighted (map (\x -> x * 7 - 100) values)

main :: Effect Unit
main = do
  let lengths = Array.range 0 17
  log (show (map (\n -> weighted (Array.range 1 n)) lengths))
  log (show (map (\n -> squares (Array.range (-n) n)) lengths))
  log (show (map (\n -> shifted (Array.range n (2 * n))) lengths))
  log (show (map (\n -> foldlWithIndex (\i t v -> t + (1 + i `mod` 2) * v) 0 (Array.range n (-3))) lengths))
  log (show (map (\n -> foldlWithIndex (\i t v -> t + (i `mod` 4) * v + i `mod` 3) 0 (Array.range 1 n)) lengths))
