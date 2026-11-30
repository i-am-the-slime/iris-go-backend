module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.List (List(..), (:))
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)

type Book = Map Int Int

main :: Effect Unit
main = do
  log "-- every eighth version of a book keyed by Int, kept in a list while the loop writes on"
  let done = foldl step { book: opening, history: Nil } (Array.range 1 100)
  for_ done.history \book -> log (describe book)
  log (describe done.book)
  where
  opening = foldl (\book i -> Map.insert ((i * 37) `mod` 101) i book) Map.empty (Array.range 1 30)
  step { book, history } i = case Map.findMin book of
    Just best -> do
      let next = Map.insert ((i * 53) `mod` 101) i (Map.delete best.key book)
      { book: next, history: if i `mod` 8 == 0 then next : history else history }
    Nothing -> { book, history }

describe :: Book -> String
describe book = show (Map.size book) <> " " <> show (Map.findMin book) <> " " <> show (Map.findMax book)
