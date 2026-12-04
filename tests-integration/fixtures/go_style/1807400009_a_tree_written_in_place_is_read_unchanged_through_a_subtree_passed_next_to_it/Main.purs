module Main where

import Prelude

import Data.Array as Array
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)

data Shelf = Shelf (Array Int) (Array Int)

overwriteShelfReadLeft :: Int -> Shelf -> Array Int -> { changed :: Shelf, seen :: String }
overwriteShelfReadLeft rounds shelf read
  | rounds > 0 = overwriteShelfReadLeft (rounds - 1) shelf read
  | otherwise = case shelf of
      Shelf left right -> { changed: Shelf (Array.updateAtIndices [ 0 /\ 0 ] left) right, seen: show read }

describe :: Shelf -> String
describe (Shelf left right) = show left <> " " <> show right

main :: Effect Unit
main = do
  let shelf = Shelf (Array.range 1 3) (Array.range 4 6)
  let result = case shelf of
        Shelf left _ -> overwriteShelfReadLeft 3 shelf left
  log result.seen
  log (describe result.changed)
