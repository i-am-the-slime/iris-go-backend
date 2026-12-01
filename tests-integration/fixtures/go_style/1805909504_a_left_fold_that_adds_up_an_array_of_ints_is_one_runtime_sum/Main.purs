module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, sum)
import Effect (Effect)
import Effect.Console (log)

total :: Array Int -> Int
total = foldl (+) 0

main :: Effect Unit
main = do
  log (show (total (Array.range 1 10000)))
  log (show (foldl (+) 100 (Array.range (-50) 47)))
  log (show (foldl (\acc x -> x + acc) 0 (Array.range 1 33)))
  log (show (sum (Array.range 1 65)))
  log (show (total (Array.replicate 40 (-3))))
  log (show (total []))
