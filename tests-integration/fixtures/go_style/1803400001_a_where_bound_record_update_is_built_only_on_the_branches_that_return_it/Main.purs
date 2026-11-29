module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.HashMap (HashMap)
import Data.HashMap as HashMap
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)

data Step = Add String Int | Take String Int | Move String String Int

type Book = { counts :: HashMap String Int, refused :: Int }

type Tree = { counts :: Map String Int, refused :: Int }

main :: Effect Unit
main = do
  log "-- a refusal records itself in the map, every other step leaves the refusal unbuilt"
  logBook (foldl book { counts: HashMap.empty, refused: 0 } steps)
  log "-- the same with an ordered map"
  logTree (foldl tree { counts: Map.empty, refused: 0 } steps)
  log "-- the book before a refusal is still the one the next step sees"
  let before = foldl book { counts: HashMap.empty, refused: 0 } (Array.take 2 steps)
  logBook (book before (Take "b" 100))
  logBook before
  where
  steps = [ Add "a" 5, Add "b" 3, Take "a" 9, Move "a" "b" 2, Move "b" "b" 1, Take "b" 4 ]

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
  countOf name = fromMaybe 0 (HashMap.lookup name current.counts)
  refusal = changed "refused" (_ + 1) current { refused = current.refused + 1 }
  changed name change b = b { counts = HashMap.insert name (change (fromMaybe 0 (HashMap.lookup name b.counts))) b.counts }

tree :: Tree -> Step -> Tree
tree current step = case step of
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
  changed name change b = b { counts = Map.insert name (change (fromMaybe 0 (Map.lookup name b.counts))) b.counts }

logBook :: Book -> Effect Unit
logBook { counts, refused } = log (show (Array.sort (HashMap.toArrayBy (/\) counts)) <> " refused " <> show refused)

logTree :: Tree -> Effect Unit
logTree { counts, refused } = log (show (Map.toUnfoldable counts :: Array _) <> " refused " <> show refused)
