module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Effect (Effect)
import Effect.Console (log)

data Step = Add String Int | Take String Int | Move String String Int

type Book = { counts :: Map String Int, refused :: Int }

main :: Effect Unit
main = do
  log "-- a refusal records itself in the map, every other step leaves the refusal unbuilt"
  logBook (foldl book empty steps)
  log "-- every version along the way is kept, so the map stays a tree"
  let versions = Array.scanl book empty steps
  for_ versions logBook
  log "-- a callback passed on to the map is called only on the paths that use its result"
  logBook (foldl (bookWith (\a b -> a + b)) empty steps)
  logBook (foldl (bookWith max) empty steps)
  where
  empty = { counts: Map.empty, refused: 0 }
  steps = [ Add "a" 5, Add "b" 3, Take "a" 9, Move "a" "b" 2, Move "b" "b" 1, Take "b" 4, Take "c" 1 ]
  for_ array action = foldl (\run version -> run *> action version) (pure unit) array

book :: Book -> Step -> Book
book current step = case step of
  Add name amount -> changed name (_ + amount) current
  Take name amount
    | countOf name < amount -> refusal
    | otherwise -> changed name (_ - amount) current
  Move from to amount
    | from == to || countOf from < amount -> refusal
    | otherwise -> current # changed from (_ - amount) # changed to (_ + amount)
  where
  countOf name = fromMaybe 0 (Map.lookup name current.counts)
  refusal = changed "refused" (_ + 1) current { refused = current.refused + 1 }

bookWith :: (Int -> Int -> Int) -> Book -> Step -> Book
bookWith combine current step = case step of
  Add name amount -> current { counts = Map.insertWith combine name amount current.counts }
  Take name amount
    | countOf name < amount -> refusal
    | otherwise -> changed name (_ - amount) current
  Move from to amount
    | from == to || countOf from < amount -> refusal
    | otherwise -> current # changed from (_ - amount) # changed to (_ + amount)
  where
  countOf name = fromMaybe 0 (Map.lookup name current.counts)
  refusal = current { counts = Map.insertWith combine "refused" 1 current.counts, refused = current.refused + 1 }

changed :: String -> (Int -> Int) -> Book -> Book
changed name change b = b { counts = Map.insert name (change (fromMaybe 0 (Map.lookup name b.counts))) b.counts }

logBook :: Book -> Effect Unit
logBook { counts, refused } = log (show (Map.toUnfoldable counts :: Array _) <> " refused " <> show refused)
