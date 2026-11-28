module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Effect (Effect)
import Effect.Console (log)

data Shape = Circle Int | Square Int

area :: Shape -> Int
area = case _ of
  Circle radius -> 3 * radius * radius
  Square side -> side * side

data Span = Span Int Int

sumSpan :: Span -> Int -> Int
sumSpan (Span low high) total
  | low > high = total
  | otherwise = sumSpan (Span (low + 1) high) (total + low)

nested :: Int -> Array Int
nested n = do
  let shape = Circle n
  let outer = area shape
  let
    inner = do
      let shape = Square n
      area shape
  let after = area shape
  [ outer, inner, after ]

shadowedByLambdas :: Int -> Array Int
shadowedByLambdas n = do
  let shape = Square n
  let measure = \shape -> area shape
  [ measure (Circle n), area shape, (\shape -> area shape + 1) (Circle 1) ]

spans :: Int -> Array Int
spans n = do
  let span = Span 1 n
  let first = sumSpan span 0
  let
    second = do
      let span = Span n (n * 2)
      sumSpan span 0
  [ first, second, sumSpan span 100 ]

main :: Effect Unit
main = do
  log (show (nested 2))
  log (show (shadowedByLambdas 3))
  log (show (spans 4))
  for_ [ Circle 1, Square 2, Circle 3 ] \shape -> log (show (area shape))
  log (show (Array.foldl (\total shape -> total + area shape) 0 [ Square 1, Circle 2, Square 3 ]))
