module Main where

import Prelude

import Data.Array as Array
import Data.Enum (enumFromTo)
import Data.Foldable (sum)
import Effect (Effect)
import Effect.Console (log)

counted :: Int -> Int -> Array Int
counted = enumFromTo

main :: Effect Unit
main = do
  log (show (counted 1 5))
  log (show (counted 5 1))
  log (show (counted 3 3))
  log (show (counted (-2) 2))
  let long = counted 1 100000
  log (show (Array.length long) <> " " <> show (sum long))
  log (show (Array.take 3 (counted 7 (-1000))))
