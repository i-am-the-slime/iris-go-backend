module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Lazy as Lazy
import Data.List as List
import Data.Set as Set
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  let xs = Array.range 1 (Array.length [ 1, 2, 3 ])
  log (show (case Lazy.force (Lazy.defer (\_ -> List.fromFoldable ([] :: Array Int))) of
    List.Cons _ List.Nil -> 1
    List.Nil -> Array.length xs
    _ -> 2))
  log (show (foldl (\acc x -> case Lazy.force (Lazy.defer (\_ -> List.fromFoldable ([] :: Array (Set.Set String)))) of
    List.Cons _ List.Nil
      | false -> acc
      | otherwise -> acc + 1
    List.Nil
      | true -> acc + x
      | otherwise -> acc - 1
    _ -> acc + 2) 0 xs))
  log (case Lazy.force (Lazy.defer (\_ -> List.Nil :: List.List String)) of
    List.Cons first _ -> first
    List.Nil -> "empty")
