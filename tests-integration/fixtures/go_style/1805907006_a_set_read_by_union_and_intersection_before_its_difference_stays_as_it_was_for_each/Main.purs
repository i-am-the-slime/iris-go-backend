module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, foldr)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Map as Map
import Data.Set as Set
import Effect (Effect)
import Effect.Console (log)

measured :: Array Int -> Array Int -> Effect (Effect String)
measured left right = pure do
  let a = Set.fromFoldable left
  let b = Set.fromFoldable right
  let both = Set.union a b
  let shared = Set.intersection a b
  let only = Set.difference a b
  let listed = foldr (\x text -> show x <> " " <> text) "" shared
  pure (listed <> "| " <> foldl (\text x -> text <> show x <> " ") "" only <> "| " <> show (Set.size both) <> " " <> show (Set.member 7 both))

prices :: Array Int -> String -> Map.Map Int String
prices keys tag = foldl (\m k -> Map.insert k (tag <> show k) m) Map.empty keys

main :: Effect Unit
main = do
  run <- measured (Array.range 1 9) [ 0, 2, 4, 6, 8, 10 ]
  run >>= log
  run >>= log
  again <- measured [] [ 7 ]
  again >>= log
  let left = prices [ 1, 2, 3 ] "l"
  let paired = Map.intersectionWith (\l r -> l <> "&" <> r) left (prices [ 2, 3, 4 ] "r")
  log (foldlWithIndex (\k text v -> text <> " " <> show k <> "=" <> v) "" paired)
  log (show (Map.size left))
