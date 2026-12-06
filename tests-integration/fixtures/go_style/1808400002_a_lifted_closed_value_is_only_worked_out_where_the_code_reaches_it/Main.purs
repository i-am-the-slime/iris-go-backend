module Main where

import Prelude

import Data.Array as Array
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref as Ref
import Partial.Unsafe (unsafeCrashWith)

-- Fails once it has counted past ten, however it is reached.
explode :: Int -> Int
explode n = if n > 10 then unsafeCrashWith "explode reached" else explode (n + 1)

neverEnds :: Int -> Int
neverEnds n = neverEnds (n + 1)

-- A loop that runs no rounds never needs its closed values.
rounds :: Int -> Int -> Int
rounds 0 total = total
rounds n total = rounds (n - 1) (total + explode 0 + neverEnds 0)

-- A closed value on a path the code does not take is never worked out.
safeDivide :: Int -> Int -> Int
safeDivide numerator denominator =
  if denominator /= 0 then numerator / denominator else explode 0

-- Nor is one a loop only needs in a round that never comes.
firstAbove :: Int -> Int -> Int
firstAbove limit n
  | n > limit = n
  | n < 0 = explode 0
  | otherwise = firstAbove limit (n + 1)

-- One a callback needs only for some elements is worked out for those only.
labels :: Array Int -> Array String
labels = map \n -> if n >= 0 then show n else show (explode 0)

main :: Effect Unit
main = do
  zero <- Ref.read =<< Ref.new 0
  log (show (rounds zero 42))
  log (show (Array.foldl (\total n -> total + safeDivide 100 n) zero (Array.range 1 1000)))
  log (show (firstAbove 1000 zero))
  log (show (labels [ zero + 1, zero + 2, zero + 3 ]))
