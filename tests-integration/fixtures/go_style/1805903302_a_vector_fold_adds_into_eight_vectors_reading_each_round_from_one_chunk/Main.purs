module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, maximum, sum)
import Data.Int (toNumber)
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  let lengths = [0, 1, 2, 7, 15, 16, 17, 31, 32, 33, 47, 100]
  let arrays = map (\n -> Array.range 1 n) lengths
  let numbers = map (map toNumber) arrays
  log (show (map (\xs -> foldl (+) 0 xs) arrays))
  log (show (map (\xs -> sum xs) numbers))
  log (show (map (\xs -> foldl max 0 (map (\x -> (x * 37) `mod` 101) xs)) arrays))
  log (show (map (\xs -> sum (Array.zipWith (*) xs xs)) arrays))
  log (show (maximum (map toNumber (Array.range (-40) (-3)))))
