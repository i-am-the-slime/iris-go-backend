module Main where

import Prelude

import Data.List (List(..), (:))
import Data.List as List
import Data.Ord (comparing)
import Effect (Effect)
import Effect.Console (log)

type Entry = { name :: String, rank :: Int }

scaledBy :: Int -> List Int -> List Int
scaledBy k xs = map (\x -> x * k - 1) xs

above :: Int -> List Int -> List Int
above limit xs = List.filter (\x -> x > limit) xs

differences :: Int -> List Int -> List Int -> List Int
differences offset = List.zipWith (\a b -> a - b + offset)

byRemainder :: Int -> List Int -> List Int
byRemainder m = List.sortBy (comparing (\x -> x `mod` m))

descending :: List Int -> List Int
descending = List.sortBy (flip compare)

byNameLength :: List Entry -> List Entry
byNameLength = List.sortBy (comparing (\entry -> entry.rank `mod` 3))

main :: Effect Unit
main = do
  let numbers = 5 : 3 : 8 : 3 : 1 : 9 : 2 : 7 : 3 : 0 : Nil
  let empty = Nil :: List Int
  log (show (scaledBy 3 numbers))
  log (show (scaledBy 3 empty))
  log (show (above 4 numbers))
  log (show (above 100 numbers))
  log (show (above (-1) numbers))
  log (show (differences 10 numbers (1 : 2 : 3 : Nil)))
  log (show (differences 10 (1 : 2 : Nil) numbers))
  log (show (differences 10 empty numbers))
  log (show (byRemainder 4 numbers))
  log (show (byRemainder 4 empty))
  log (show (descending numbers))
  log (show (descending (1 : Nil)))
  let entries = map (\rank -> { name: "e" <> show rank, rank }) (List.range 1 9)
  log (show (map _.name (byNameLength entries)))
  let kept = above 2 (scaledBy 2 numbers)
  log (show (List.length kept) <> " " <> show (List.reverse kept))
  log (show (map (_ * 2) (List.filter (_ > 2) (List.zipWith (+) numbers numbers))))
  log (show (List.filter (_ > 5) (map (_ + 1) (List.filter (_ /= 3) numbers))))
  log (show (map (\x -> x - 1) (map (_ * 10) (List.filter (_ > 100) numbers))))
