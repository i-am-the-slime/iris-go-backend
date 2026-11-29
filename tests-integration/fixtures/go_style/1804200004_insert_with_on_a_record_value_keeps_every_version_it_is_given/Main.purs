module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (logShow)

type Tally = { count :: Int, total :: Int, last :: Int }

main :: Effect Unit
main = do
  let readings = [ 3 /\ 10, 1 /\ 4, 3 /\ 7, 2 /\ 1, 1 /\ 9, 3 /\ 2 ]
  let early = foldl tally Map.empty (Array.take 3 readings)
  let late = foldl tally early (Array.drop 3 readings)
  let branched = foldl tally early [ 1 /\ 100 ]
  logShow (Map.toUnfoldable early :: Array (Int /\ Tally))
  logShow (Map.toUnfoldable late :: Array (Int /\ Tally))
  logShow (Map.toUnfoldable branched :: Array (Int /\ Tally))
  logShow (Map.toUnfoldable (Map.update (\old -> if old.count > 1 then Just old { total = 0 } else Nothing) 1 late) :: Array (Int /\ Tally))
  where
  tally tallies (sensor /\ reading) = Map.insertWith merged sensor { count: 1, total: reading, last: reading } tallies
  merged old new = old { count = old.count + new.count, total = old.total + new.total, last = new.last }
