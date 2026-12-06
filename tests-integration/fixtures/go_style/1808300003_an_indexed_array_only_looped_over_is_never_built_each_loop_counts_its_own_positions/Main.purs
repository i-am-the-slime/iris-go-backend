module Main where

import Prelude

import Control.Alternative (guard)
import Data.Array as Array
import Data.Foldable (any, foldl, sum)
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..), snd)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  log "-- every pair of different words, each pair once"
  log (show (pairs words))
  log (show (pairCount words))
  log "-- an indexed array read by a fold, a search and a map"
  log (show (weighted numbers))
  log "-- a mapWithIndex inside a concatMap counts the positions of its own array"
  log (show (offsets numbers [ 7, 8, 9 ]))
  log (show (sum (offsets numbers [ 7, 8, 9 ])))
  log "-- the indexed array also read at a position is built once"
  log (show (firstAndPairs numbers))
  log "-- a field taken out of each pair, read by two loops"
  log (show (sameRemainder (map (\n -> Tuple (show n) (n `mod` 3)) (Array.range 1 7))))
  where
  words = map (\n -> show (n * n)) (Array.range 1 4)
  numbers = map (_ * 3) (Array.range 1 5)

pairs :: Array String -> Array String
pairs xs = do
  i /\ a <- indexed
  j /\ b <- indexed
  guard (i < j)
  pure (a <> "+" <> b)
  where
  indexed = Array.mapWithIndex (/\) xs

pairCount :: Array String -> Int
pairCount xs = Array.length do
  i /\ _ <- indexed
  j /\ _ <- indexed
  guard (i /= j)
  pure unit
  where
  indexed = Array.mapWithIndex (/\) xs

weighted :: Array Int -> { total :: Int, big :: Boolean, shown :: Array String }
weighted xs =
  { total: foldl (\total (Tuple i x) -> total + i * x) 0 indexed
  , big: any (\(Tuple i x) -> i * x > 40) indexed
  , shown: map (\(Tuple i x) -> show i <> ":" <> show x) indexed
  }
  where
  indexed = Array.mapWithIndex Tuple xs

offsets :: Array Int -> Array Int -> Array Int
offsets xs ys = do
  x <- xs
  Array.mapWithIndex (\i y -> x * 100 + i * 10 + y) ys

firstAndPairs :: Array Int -> { first :: Maybe Int, sums :: Array Int }
firstAndPairs xs = { first: map snd (Array.index indexed 1), sums: map (\(Tuple i x) -> i + x) indexed }
  where
  indexed = Array.mapWithIndex Tuple xs

sameRemainder :: Array (Tuple String Int) -> Int
sameRemainder measured = Array.length do
  i /\ a <- indexed
  j /\ b <- indexed
  guard (i < j && a == b)
  pure unit
  where
  indexed = Array.mapWithIndex (/\) (map snd measured)
