module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (log)

type Book = Map (Int /\ Int) Int

main :: Effect Unit
main = do
  log "-- a version saved in a record field stays as it was while the loop writes on"
  let done = foldl step { book: opening, saved: opening } (Array.range 1 100)
  log (describe done.saved)
  log (describe done.book)
  where
  opening = foldl (\book i -> Map.insert (((i * 37) `mod` 101) /\ 0) i book) Map.empty (Array.range 1 30)
  step { book, saved } i = case Map.findMin book of
    Just best -> do
      let next = Map.insert (((i * 53) `mod` 101) /\ 1) i (Map.delete best.key book)
      { book: next, saved: if i == 45 then next else saved }
    Nothing -> { book, saved }

describe :: Book -> String
describe book = show (Map.size book) <> " " <> show (Map.findMin book) <> " " <> show (Map.findMax book)
