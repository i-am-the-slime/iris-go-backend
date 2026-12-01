module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (find, foldl, sum)
import Data.FoldableWithIndex (foldlWithIndex)
import Effect (Effect)
import Effect.Console (log)

weighted :: Array Int -> Int
weighted = foldlWithIndex (\index total value -> total + (1 + index `mod` 2) * value) 0

main :: Effect Unit
main = do
  let xs = [1, 2, 3]
  let ys = [10, 20]
  log (show (weighted (xs <> ys)) <> " " <> show (sum (xs <> ys)))
  log (show (weighted (Array.concat [xs, [], ys, [7]])) <> " " <> show (weighted (Array.concat ([] :: Array (Array Int)))))
  log (show (Array.mapWithIndex (\i x -> i * 100 + x) (Array.concat [xs, ys])))
  log (show (foldlWithIndex (\i acc x -> acc <> [i * 100 + x]) [] (Array.filter (_ > 2) (xs <> ys))))
  log (show (foldl (\acc x -> acc * 10 + x) 0 (ys <> xs)))
  log (show (find (_ > 2) (Array.concat [xs, ys])))
  log (show (xs <> ys) <> " " <> show xs <> " " <> show ys)
