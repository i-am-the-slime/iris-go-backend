module Main where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Foldable (foldl, for_)

offsetsBack :: Int -> Int
offsetsBack position = foldl (\best offset -> max best (offset * 3 `mod` 7)) 0 (if position == 0 then [] else Array.range 1 (min position 64))

evensUpTo :: Int -> Array Int
evensUpTo limit = Array.filter (\number -> number `mod` 2 == 0) (if limit > 10 then Array.range 10 limit else Array.range 0 limit)

squaresOf :: Int -> Array Int
squaresOf choice = map (\number -> number * number) case choice of
  0 -> []
  1 -> Array.range 1 3
  _ -> Array.range 1 choice <#> (_ + 1)

sumUnless :: Boolean -> Int -> Int
sumUnless skipped count = ST.run do
  total <- STRef.new 0
  for_ (if skipped then [] else Array.range 1 count) \number -> STRef.modify (_ + number) total
  STRef.read total

main :: Int -> Boolean -> { back :: Int, evens :: Array Int, squares :: Array Int, sum :: Int }
main number skipped = { back: offsetsBack number, evens: evensUpTo number, squares: squaresOf number, sum: sumUnless skipped number }
