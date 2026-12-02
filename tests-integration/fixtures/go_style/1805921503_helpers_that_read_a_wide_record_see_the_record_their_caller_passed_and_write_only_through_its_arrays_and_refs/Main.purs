module Main where

import Prelude

import Control.Monad.ST.Class (liftST)
import Control.Monad.ST.Global (Global)
import Data.Array as Array
import Data.Array.ST (STArray)
import Data.Array.ST as STArray
import Data.Foldable (foldl)
import Data.Maybe (fromMaybe)
import Effect (Effect, forE)
import Effect.Console (log)
import Effect.Ref (Ref)
import Effect.Ref as Ref

type Tables =
  { counts :: STArray Global Int
  , total :: Ref Int
  , names :: Array String
  , weights :: Array Int
  , label :: String
  , scale :: Int
  }

type Totals = { names :: Array String, weights :: Array Int, label :: String, sum :: Int, steps :: Int }

main :: Effect Unit
main = do
  counts <- STArray.unsafeThaw (Array.replicate 4 0) # liftST
  total <- Ref.new 0
  let tables = { counts, total, names: [ "north", "east", "south", "west" ], weights: [ 1, 2, 3, 4 ], label: "first", scale: 2 }
  forE 0 20 \step -> tally tables (step `mod` 4)
  log =<< describe tables 0
  let renamed = tables { label = "renamed", scale = 3 }
  tally renamed 1
  log =<< describe renamed 0
  log =<< describe tables 0
  let later = reader tables
  log (later 2)
  let final = foldl step { names: tables.names, weights: tables.weights, label: "fold", sum: 0, steps: 0 } (Array.range 1 6)
  log (final.label <> " " <> show final.sum <> " " <> show final.steps)
  where
  step totals index = do
    let seen = weigh totals 0 0
    totals { sum = totals.sum + seen * index, steps = totals.steps + 1, weights = totals.weights <> [ index ] }

tally :: Tables -> Int -> Effect Unit
tally tables index = do
  void (STArray.modify index (_ + tables.scale) tables.counts # liftST)
  Ref.modify_ (_ + at index tables.weights) tables.total
  when (index == 3) (bump tables 2)

bump :: Tables -> Int -> Effect Unit
bump tables times
  | times <= 0 = pure unit
  | otherwise = do
      Ref.modify_ (_ + 100) tables.total
      bump tables (times - 1)

describe :: Tables -> Int -> Effect String
describe tables index
  | index >= Array.length tables.names = do
      total <- Ref.read tables.total
      pure (tables.label <> " total " <> show total)
  | otherwise = do
      counts <- STArray.freeze tables.counts # liftST
      rest <- describe tables (index + 1)
      pure (fromMaybe "" (Array.index tables.names index) <> "=" <> show (at index counts) <> " " <> rest)

reader :: Tables -> Int -> String
reader tables index = tables.label <> ":" <> fromMaybe "" (Array.index tables.names index)

weigh :: Totals -> Int -> Int -> Int
weigh totals index sum
  | index >= Array.length totals.weights = sum + totals.steps
  | otherwise = weigh totals (index + 1) (sum + at index totals.weights)

at :: Int -> Array Int -> Int
at index values = fromMaybe 0 (Array.index values index)
