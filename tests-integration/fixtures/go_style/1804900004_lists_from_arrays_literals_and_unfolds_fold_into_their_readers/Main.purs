module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, foldr, for_, length, sum)
import Data.List (List(..), (:))
import Data.List as List
import Data.Maybe (Maybe(..))
import Data.Tuple.Nested ((/\))
import Data.Unfoldable (unfoldr)
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  log (show (sum (List.filter (_ > 2) (List.fromFoldable readings))))
  log (show (Array.fromFoldable (List.reverse (List.fromFoldable readings))))
  log (show (foldr (\reading text -> show reading <> text) "" (List.fromFoldable readings)))
  log (show (length (1 : 2 : 3 : Nil) :: Int) <> " " <> show (Array.fromFoldable (4 : 5 : Nil)))
  log (show (Array.fromFoldable (countdown 6)))
  log (show (sum (countdown 100)))
  log (show (foldl (+) 0 (List.range 1 10)))
  log (show (List.toUnfoldable (List.fromFoldable readings <#> (_ * 2)) :: Array Int))
  for_ (List.reverse (List.fromFoldable readings)) \reading -> log ("reading " <> show reading)
  log (show (Array.fromFoldable (List.fromFoldable (Array.range 1 5))))
  where
  readings = [ 3, 1, 4, 1, 5, 9, 2, 6 ]

countdown :: Int -> List Int
countdown = unfoldr \n -> if n <= 0 then Nothing else Just (n /\ (n - 1))
