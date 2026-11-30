module Main where

import Prelude

import Control.Monad (when)
import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)

data Command = Book Int String | Cancel Int | Move Int Int

type Board = { slots :: Map Int String, bookings :: Map String Int, misses :: Int }

step :: Command -> Board -> Maybe Board
step command board = case command of
  Book slot who -> case Map.lookup slot board.slots of
    Just _ -> Nothing
    Nothing
      | Map.lookup who board.bookings == Just 3 -> Nothing
      | otherwise -> Just board { slots = Map.insert slot who board.slots, bookings = Map.insertWith (+) who 1 board.bookings }
  Cancel slot -> do
    who <- Map.lookup slot board.slots
    pure board { slots = Map.delete slot board.slots, bookings = Map.update less who board.bookings }
  Move from to -> do
    who <- Map.lookup from board.slots
    when (Map.member to board.slots) Nothing
    pure board { slots = Map.insert to who (Map.delete from board.slots) }
  where
  less count = if count > 1 then Just (count - 1) else Nothing

orKeep :: Board -> Command -> Board
orKeep board command = fromMaybe board (step command board)

orCount :: Board -> Command -> Board
orCount board command = case step command board of
  Nothing -> board { misses = board.misses + 1 }
  Just booked -> booked

commandAt :: Int -> Command
commandAt i = do
  let slot = (i * 7) `mod` 50
  let who = "guest " <> show ((i * 3) `mod` 20)
  case i `mod` 4 of
    0 -> Cancel ((i * 3) `mod` 50)
    1 -> Move slot ((i * 13) `mod` 50)
    _ -> Book slot who

summary :: Board -> String
summary board = Array.intercalate "\n"
  [ "  slots " <> show (Map.size board.slots) <> " " <> show (Map.lookup 7 board.slots)
  , "  bookings " <> show (Map.toUnfoldable board.bookings :: Array (Tuple String Int))
  , "  misses " <> show board.misses
  ]

empty :: Board
empty = { slots: Map.empty, bookings: Map.empty, misses: 0 }

main :: Effect Unit
main = do
  let commands = map commandAt (Array.range 1 20000)
  log "-- kept where a command fails"
  log (summary (foldl orKeep empty commands))
  log "-- counted where a command fails"
  log (summary (foldl orCount empty commands))
  log "-- a few commands"
  log (summary (foldl orCount empty (Array.take 9 commands)))
