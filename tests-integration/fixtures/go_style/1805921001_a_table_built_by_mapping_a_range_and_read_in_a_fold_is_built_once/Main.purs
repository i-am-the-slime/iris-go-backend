module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (fromMaybe)
import Data.String as String
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  log (show (nameLengths 7 100))
  log (show (squaresSummed 7 100))
  log (show (labelsJoined 3))

-- | `names` is read once per step of the fold: each name is built once, read many times.
nameLengths :: Int -> Int -> Int
nameLengths clients steps = foldl addName 0 (Array.range 1 steps)
  where
  names = map (\id -> "client-" <> show id) (Array.range 0 (clients - 1))
  addName total step = total + String.length (fromMaybe "" (Array.index names (step `mod` clients)))

-- | An element as cheap to compute as to read is still computed where it is read.
squaresSummed :: Int -> Int -> Int
squaresSummed size steps = foldl addSquare 0 (Array.range 1 steps)
  where
  squares = map (\n -> n * n) (Array.range 0 (size - 1))
  addSquare total step = total + fromMaybe 0 (Array.index squares (step `mod` size))

-- | Read outside any loop, a table of strings needs no storage either.
labelsJoined :: Int -> String
labelsJoined size = do
  let labels = map (\n -> "label " <> show n) (Array.range 1 size)
  fromMaybe "" (Array.index labels 0) <> " / " <> fromMaybe "" (Array.index labels (size - 1))
