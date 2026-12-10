module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, foldr, for_, product)
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = for_ [ 1, 2, 3 ] \n -> do
  let elements = Array.nub [ 1.5, -2.5, 4.0 ]
  let steps = Array.replicate n 0.5
  let alternating = foldr (\_ acc -> foldl (\p x -> p * x) 1 (Array.nub [ -11, acc ])) 3 steps
  log (show alternating <> " " <> show (Array.index elements alternating))
  let sorted = foldr (\_ acc -> product (Array.sort [ -1, acc, 1 ])) 1 steps
  log (show sorted <> " " <> show (Array.index elements sorted))
