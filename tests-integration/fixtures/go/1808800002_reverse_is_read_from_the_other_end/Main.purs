module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, foldr, sum)
import Data.List (List(..), (:))
import Data.List as List

numbers :: Array Int
numbers = Array.range 1 5

-- A map over a reversed array reads the array from its end and stores each
-- element at its position in the reversed array.
mapReversed :: Array Int -> Array Int
mapReversed xs = map (_ * 2) (Array.reverse xs)

shownReversed :: Array Int -> Array String
shownReversed xs = Array.reverse xs <#> show <#> (_ <> "?")

foldlReversed :: Array Int -> Int
foldlReversed xs = foldl (\a x -> a * 10 + x) 0 (Array.reverse xs)

-- `foldr` over a reversed array reads it from the front.
foldrReversed :: Array Int -> Int
foldrReversed xs = foldr (\x a -> a * 10 + x) 0 (Array.reverse (xs <#> (_ + 1)))

filteredReversed :: Array Int -> Array Int
filteredReversed xs = Array.filter (_ > 2) (Array.reverse xs)

rangeReversed :: Int -> Array Int
rangeReversed n = map (_ * 3) (Array.reverse (Array.range 1 n))

-- An Int sum does not depend on the order it adds in.
sumReversed :: Array Int -> Int
sumReversed xs = sum (Array.reverse xs)

-- Positions a mapWithIndex reads stay those of the reversed array.
indexedReversed :: Array Int -> Array Int
indexedReversed xs = Array.mapWithIndex (\i x -> i * 100 + x) (Array.reverse xs)

type Stack = { items :: List Int, size :: Int }

push :: Int -> Stack -> Stack
push x stack = { items: x : stack.items, size: stack.size + 1 }

-- The list is walked once from its front and the array turned round in place,
-- rather than reversed cell by cell first.
oldestFirst :: Stack -> Array Int
oldestFirst stack = Array.fromFoldable (List.reverse stack.items)

stacks :: Array Stack
stacks = numbers <#> \n -> foldl (flip push) { items: Nil, size: 0 } (Array.range 1 n)

main :: { ints :: Array (Array Int), oldestFirst :: Array (Array Int), shown :: Array String }
main =
  { ints:
      [ mapReversed numbers
      , [ foldlReversed numbers, foldrReversed numbers, sumReversed numbers ]
      , filteredReversed numbers
      , rangeReversed 4
      , indexedReversed numbers
      ]
  , oldestFirst: map oldestFirst stacks
  , shown: shownReversed numbers
  }
