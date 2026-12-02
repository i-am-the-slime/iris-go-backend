module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Console (logShow)

object :: Array (String /\ Int) -> Map String Int
object = Map.fromFoldable

counted :: Array String -> Map String Int
counted = foldl (\counts key -> Map.insertWith (+) key 1 counts) Map.empty

main :: Effect Unit
main = do
  let small = object [ "b" /\ 1, "a" /\ 2, "b" /\ 3, "c" /\ 4 ]
  logShow (Map.toUnfoldable small :: Array (String /\ Int))
  logShow (Map.lookup "b" small)
  let grown = object (map (\index -> show (index `mod` 11) /\ index) (Array.range 1 30))
  logShow (Map.toUnfoldable grown :: Array (String /\ Int))
  let words = [ "x", "y", "x", "z", "w", "v", "u", "t", "s", "r", "q", "x", "y" ]
  logShow (Map.toUnfoldable (counted words) :: Array (String /\ Int))
  logShow (Map.toUnfoldable (counted (Array.take 4 words)) :: Array (String /\ Int))
  logShow (Map.size (Map.delete "x" (counted (Array.take 3 words))))
