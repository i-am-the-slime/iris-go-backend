module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)

words :: Array String
words = [ "pear", "fig", "pear", "plum", "fig", "pear" ]

countedByAlter :: Array String -> Map.Map String Int
countedByAlter = foldl (\counts word -> Map.alter (\seen -> Just (fromMaybe 0 seen + 1)) word counts) Map.empty

countedByInsertWith :: Array String -> Map.Map String Int
countedByInsertWith = foldl (\counts word -> Map.insertWith (+) word 1 counts) Map.empty

countedFromPairs :: Array String -> Map.Map String Int
countedFromPairs ws = Map.fromFoldableWith (+) (map (\word -> Tuple word 1) ws)

pairsOfInts :: Array (Tuple Int String)
pairsOfInts = Array.mapWithIndex (\i _ -> Tuple (i `mod` 3) ("tag" <> show (i `mod` 2))) (Array.replicate 7 unit)

main :: Effect Unit
main = do
  log (show (Map.toUnfoldable (countedByAlter words) :: Array (Tuple String Int)))
  log (show (Map.toUnfoldable (countedByInsertWith words) :: Array (Tuple String Int)))
  log (show (Map.toUnfoldable (countedFromPairs words) :: Array (Tuple String Int)))
  log (show (Map.toUnfoldable (foldl (\m k -> Map.alter (\c -> Just (fromMaybe 0 c + 1)) k m) Map.empty pairsOfInts) :: Array (Tuple (Tuple Int String) Int)))
  log (show (Map.size (countedByAlter [])))
