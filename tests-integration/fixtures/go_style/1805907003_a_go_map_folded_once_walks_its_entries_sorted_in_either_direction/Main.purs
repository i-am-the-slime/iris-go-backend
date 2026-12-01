module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (all, any, foldl, foldr)
import Data.FoldableWithIndex (foldlWithIndex, foldrWithIndex)
import Data.Map as Map
import Effect (Effect)
import Effect.Console (log)

squares :: Int -> Map.Map Int Int
squares n = foldl (\m k -> Map.insert (7 * k `mod` n) (k * k) m) Map.empty (Array.range 1 n)

named :: Array String -> Map.Map String Int
named = foldl (\m word -> Map.insertWith (+) word 1 m) Map.empty

main :: Effect Unit
main = do
  log (foldl (\text v -> text <> " " <> show v) "" (squares 40))
  log (foldr (\v text -> text <> " " <> show v) "" (squares 40))
  log (foldlWithIndex (\k text v -> text <> " " <> show k <> ":" <> show v) "" (squares 9))
  log (foldrWithIndex (\k v text -> text <> " " <> show k <> ":" <> show v) "" (squares 9))
  log (show (Array.length (foldl (\keys k -> Array.snoc keys k) [] (squares 50))))
  log (show (any (_ > 1000) (squares 33)) <> " " <> show (all (_ > 0) (squares 33)))
  log (foldrWithIndex (\word n text -> word <> "=" <> show n <> " " <> text) "" (named [ "fig", "apple", "fig", "zest", "\xE9clair", "Apple" ]))
  log (show (foldl (+) 0 (squares 0)))
