module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (find, findMap, foldl)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)

firstAfter :: Maybe Int -> Array Int -> Maybe Int
firstAfter start = foldl (\found x -> case found of
  Nothing | x > 2 -> Just x
  _ -> found) start

main :: Effect Unit
main = do
  let values = Array.range 1 10000
  log (show (find (_ == 9999) values) <> " " <> show (find (_ == -1) values))
  log (show (find (\x -> x `mod` 7 == 0) values))
  log (show (find (_ > 0) ([] :: Array Int)))
  log (show (find (\s -> s == "b") ["a", "b", "b"]))
  log (show (findMap (\x -> if x > 3 then Just (x * 100) else Nothing) [1, 5, 9]))
  log (show (firstAfter Nothing [1, 3, 4]) <> " " <> show (firstAfter (Just 0) [1, 3, 4]))
