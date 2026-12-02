module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)

type Tally = { counts :: Map Int Int, labels :: Map Int String }

record :: Tally -> Int -> Tally
record tally n = do
  let bucket = (n * 7) `mod` 23 - 5
  { counts: Map.insertWith (+) bucket 1 tally.counts
  , labels: Map.insert bucket ("seen " <> show n) tally.labels
  }

spreadKeys :: Array Int
spreadKeys = [ 4000, 0, -3000, 1000000000, 7, 6, 5, 4, 3, 2, 1 ]

fillIn :: Map Int Int -> Int -> Map Int Int
fillIn table key = Map.insert key (key * 2) table

main :: Effect Unit
main = do
  let tally = foldl record { counts: Map.empty, labels: Map.empty } (Array.range 1 1000)
  for_ [ -5, 0, 17, 18, 40 ] \bucket ->
    log ("bucket " <> show bucket <> ": " <> show (fromMaybe 0 (Map.lookup bucket tally.counts)) <> " " <> fromMaybe "never" (Map.lookup bucket tally.labels))
  let pruned = foldl (flip Map.delete) tally.counts [ -5, 3, 17, 99 ]
  log ("pruned: " <> show (Map.toUnfoldable pruned :: Array (Int /\ Int)))
  log ("size: " <> show (Map.size pruned) <> ", has 3: " <> show (Map.member 3 pruned) <> ", has 4: " <> show (Map.member 4 pruned))
  log ("weighted: " <> show (foldlWithIndex (\key total count -> total + key * count) 0 pruned))
  let spread = foldl fillIn Map.empty spreadKeys
  log ("spread: " <> show (Map.toUnfoldable spread :: Array (Int /\ Int)))
  log ("spread keys: " <> show (Array.fromFoldable (Map.keys spread)))
  let filled = foldl fillIn spread (Array.range 8 2000)
  log ("filled: " <> show (Map.size filled) <> " entries, 1999 holds " <> show (Map.lookup 1999 filled) <> ", -1 holds " <> show (Map.lookup (-1) filled))
  log ("filled sum: " <> show (foldl (+) 0 filled))
  let letters = foldl (\table c -> Map.insertWith (<>) c "!" table) Map.empty [ 'q', 'a', 'z', 'a', 'm' ]
  log ("letters: " <> show (Map.toUnfoldable letters :: Array (Char /\ String)))
