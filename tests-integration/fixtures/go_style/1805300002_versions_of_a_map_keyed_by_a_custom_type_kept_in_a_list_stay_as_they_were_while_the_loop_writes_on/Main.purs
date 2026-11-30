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

data Price = Bid Int | Ask Int

derive instance Eq Price
derive instance Ord Price

instance Show Price where
  show (Bid cents) = "Bid " <> show cents
  show (Ask cents) = "Ask " <> show cents

type Book = Map Price Int

main :: Effect Unit
main = do
  log "-- every tenth version of a book keyed by a custom price, kept in a list while the loop writes on"
  let done = foldl step { book: opening, history: Nil } (Array.range 1 100)
  for_ done.history \book -> log (describe book)
  log (describe done.book)
  where
  opening = foldl (\book i -> Map.insert (price i) i book) Map.empty (Array.range 1 20)
  step { book, history } i = case Map.findMax book of
    Just best -> do
      let next = Map.insert (price (i * 31)) i (Map.delete best.key book)
      { book: next, history: if i `mod` 10 == 0 then next : history else history }
    Nothing -> { book, history }
  price i = if i `mod` 2 == 0 then Bid (i `mod` 97) else Ask (i `mod` 89)

describe :: Book -> String
describe book = show (Map.size book) <> " " <> show (Map.findMin book) <> " " <> show (Map.findMax book)
