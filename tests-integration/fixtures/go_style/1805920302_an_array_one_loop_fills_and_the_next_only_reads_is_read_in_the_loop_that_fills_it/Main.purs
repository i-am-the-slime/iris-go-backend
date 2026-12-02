module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref as Ref

weighted :: Array Int -> Int
weighted = foldlWithIndex (\index total value -> total + (1 + index `mod` 2) * value) 0

main :: Effect Unit
main = do
  let input = Array.range 1 10
  running <- Ref.new 0
  sums <- traverse (\x -> Ref.modify (_ + x) running) input
  log (show (weighted sums))
  again <- traverse (\x -> Ref.modify (_ + x) running) input
  log (show (foldlWithIndex (\index total value -> total + (1 + index `mod` 2) * value) 0 again))
  positions <- traverse (\x -> Ref.modify (_ + x) running) input
  log (show (foldlWithIndex (\index total _ -> total + index) 0 positions))
  total <- Ref.new 100
  shifted <- traverse (\x -> Ref.modify (_ - x) total) input
  final <- Ref.read total
  log (show (foldl (\sum value -> sum + value * final) 0 shifted))
  counter <- Ref.new 0
  seen <- traverse (\x -> Ref.modify (_ + 1) counter <#> \count -> x * count) input
  for_ seen \value -> log (show value)
  log (show (Array.length seen) <> " " <> show (weighted seen))
  doubled <- traverse (\x -> do
    log ("doubling " <> show x)
    pure (x * 2)) (Array.range 1 3)
  log (show (foldl (\product value -> product * value `div` 2) 1 doubled))
