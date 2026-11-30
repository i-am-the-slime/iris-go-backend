module Main where

import Prelude

import Control.Monad (when)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)

type Warehouse = { shelves :: Map Int Int, refused :: Int }

stock :: Int -> Int -> Warehouse -> Either String Warehouse
stock shelf amount warehouse = do
  stocked <- placed shelf amount warehouse
  when (amount `mod` 4 == 0) (Left "inspection")
  pure stocked

placed :: Int -> Int -> Warehouse -> Either String Warehouse
placed shelf amount warehouse
  | amount > 6 = placed ((shelf + 1) `mod` 7) (amount - 6) warehouse { shelves = Map.insertWith (+) shelf 6 warehouse.shelves }
  | otherwise = do
      let shelves = Map.insertWith (+) shelf amount warehouse.shelves
      when (Map.size shelves > 5) (Left "no room")
      pure warehouse { shelves = shelves }

deliver :: Warehouse -> Int -> Warehouse
deliver warehouse i = case stock (i `mod` 7) (i `mod` 15 + 1) warehouse of
  Left _ -> warehouse { refused = warehouse.refused + 1 }
  Right stocked -> stocked

summary :: Warehouse -> String
summary warehouse = show (Map.toUnfoldable warehouse.shelves :: Array (Tuple Int Int)) <> " refused " <> show warehouse.refused

main :: Effect Unit
main = do
  log (summary (foldl deliver { shelves: Map.empty, refused: 0 } (Array.range 1 12)))
  log (summary (foldl deliver { shelves: Map.empty, refused: 0 } (Array.range 1 500)))
