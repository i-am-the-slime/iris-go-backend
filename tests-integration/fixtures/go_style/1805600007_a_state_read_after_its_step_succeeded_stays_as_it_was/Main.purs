module Main where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)

type Counter = { counts :: Map Int Int, before :: Int, failures :: Int }

count :: Int -> Counter -> Either String Counter
count key counter = case Map.lookup key counter.counts of
  Just 4 -> Left "saturated"
  _ -> Right counter { counts = Map.insertWith (+) key 1 counter.counts }

tally :: Counter -> Int -> Counter
tally counter key = case count key counter of
  Left _ -> counter { failures = counter.failures + 1 }
  Right counted -> counted { before = counted.before + sizeOf key counter.counts }
  where
  sizeOf k counts = case Map.lookup k counts of
    Nothing -> 0
    Just n -> n

type Versions = { now :: Counter, was :: Counter }

remembering :: Versions -> Int -> Versions
remembering versions key = case count key versions.now of
  Left _ -> versions { now = versions.now { failures = versions.now.failures + 1 } }
  Right counted -> { now: counted, was: versions.now }

summary :: Counter -> String
summary counter =
  show (Map.toUnfoldable counter.counts :: Array (Tuple Int Int)) <> " before " <> show counter.before
    <> " failures " <> show counter.failures

main :: Effect Unit
main = do
  log (summary (foldl tally { counts: Map.empty, before: 0, failures: 0 } (map (\i -> (i * 5) `mod` 13) (Array.range 1 100))))
  let versions = foldl remembering { now: { counts: Map.empty, before: 0, failures: 0 }, was: { counts: Map.empty, before: 0, failures: 0 } } (map (\i -> (i * 3) `mod` 7) (Array.range 1 40))
  log (summary versions.now)
  log (summary versions.was)
