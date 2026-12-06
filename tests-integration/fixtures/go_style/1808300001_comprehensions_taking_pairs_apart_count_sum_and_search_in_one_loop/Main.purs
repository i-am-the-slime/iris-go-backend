module Main where

import Prelude

import Control.Alternative (guard)
import Data.Array as Array
import Data.Foldable (all, any, foldl, sum)
import Data.Tuple (Tuple(..))
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)

type Point = { x :: Int, y :: Int }

main :: Effect Unit
main = do
  log "-- the pairs of paths whose segments cross, counted"
  log (show (crossings paths))
  log "-- the sum of a comprehension over zipped pairs and a second array"
  log (show (pairSum [ 1, 2, 3, 4, 5 ]))
  log "-- any and all over a comprehension nesting a loop leave both loops"
  log (show (anyProduct 8 [ 1, 2, 3, 4 ]))
  log (show (anyProduct 100 [ 1, 2, 3, 4 ]))
  log (show (allSums [ 1, 2, 3 ]))
  log (show (allSums [ 1, -5, 3 ]))
  log "-- any over a comprehension that only guards, with no loop"
  log (show (map guardedAny (Array.range 1 3)))
  log "-- any over a comprehension of one loop taking pairs apart"
  log (show (any (_ > 4) (sums [ 1, 2, 3, 4 ])))
  log "-- a fold from the left over pairs taken apart and a second array"
  log (show (folded [ 1, 2, 3 ]))
  where
  paths =
    [ [ { x: 0, y: 0 }, { x: 10, y: 0 }, { x: 10, y: 10 } ]
    , [ { x: 2, y: -2 }, { x: 2, y: 6 } ]
    , [ { x: -4, y: 4 }, { x: 16, y: 4 } ]
    , [ { x: 8, y: -8 }, { x: 8, y: 20 }, { x: 0, y: 20 } ]
    ]

crossings :: Array (Array Point) -> Int
crossings paths = Array.length do
  i /\ p <- indexed
  j /\ q <- indexed
  guard (i < j)
  Tuple a b <- Array.zip p (Array.drop 1 p)
  Tuple c d <- Array.zip q (Array.drop 1 q)
  guard (crosses a b c d || crosses c d a b)
  pure unit
  where
  indexed = Array.mapWithIndex (/\) paths

crosses :: Point -> Point -> Point -> Point -> Boolean
crosses a b c d =
  a.y == b.y && c.x == d.x
    && between c.x a.x b.x
    && between a.y c.y d.y
  where
  between v l h = v > min l h && v < max l h

pairSum :: Array Int -> Int
pairSum xs = sum do
  a /\ b <- Array.zip xs (Array.reverse xs)
  c <- xs
  guard (a < c)
  pure (a * b + c)

anyProduct :: Int -> Array Int -> Boolean
anyProduct limit xs = any (_ > limit) do
  a /\ b <- Array.zip xs (Array.reverse xs)
  c <- xs
  pure (a * b + c)

allSums :: Array Int -> Boolean
allSums xs = all (_ > 0) do
  a /\ b <- Array.zip xs (Array.reverse xs)
  c <- xs
  pure (a + b + c)

sums :: Array Int -> Array Int
sums xs = do
  a /\ b <- Array.zip xs (Array.reverse xs)
  pure (a + b)

folded :: Array Int -> Int
folded xs = foldl (\total x -> total * 3 + x) 0 do
  a /\ b <- Array.zip xs (Array.reverse xs)
  c <- xs
  pure (a - b + c)

guardedAny :: Int -> Boolean
guardedAny x = any (_ > 3) doubled
  where
  doubled :: Array Int
  doubled = do
    guard (x > 1)
    pure (x * 2)
