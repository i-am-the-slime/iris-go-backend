module Main where

import Prelude

import Data.Array as Array
import Data.FoldableWithIndex (foldlWithIndex, foldrWithIndex)
import Effect (Effect)
import Effect.Console (log)

weighted :: Array Int -> Int
weighted = foldlWithIndex (\index total value -> total + (1 + index `mod` 2) * value) 0

main :: Effect Unit
main = do
  let values = Array.range 1 10
  log (show (weighted (Array.filter (\x -> x `mod` 2 == 0) values)))
  log (show (foldlWithIndex (\i acc x -> acc <> [i * 100 + x]) [] (Array.filter (_ > 6) values)))
  log (show (Array.mapWithIndex (\i x -> i * 100 + x) (Array.filter (_ > 7) values)))
  log (show (Array.mapWithIndex (\i x -> i * 100 + x) (Array.filter (_ > 6) (map (_ * 2) (Array.filter (_ < 6) values)))))
  log (show (Array.filter (_ > 302) (Array.mapWithIndex (\i x -> i * 100 + x) values)))
  log (show (foldrWithIndex (\i x acc -> acc <> [i * 100 + x]) [] (Array.filter (_ > 7) values)))
  log (show (weighted (Array.filter (_ > 100) values)))
