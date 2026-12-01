module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Map as Map
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)

words :: Array String
words = [ "ﬀ", "𝒜", "a", "z", "ﬀa", "𝒜b", "aa", "" ]

keys :: Array (Tuple Int String)
keys = Array.concatMap (\shelf -> map (\word -> Tuple shelf word) words) [ 3, 1, 2, 1, 0, 4 ]

main :: Effect Unit
main = do
  let counted = foldl (\m k -> Map.insertWith (+) k 1 m) Map.empty keys
  log (foldlWithIndex (\(Tuple shelf word) text n -> text <> " " <> show shelf <> word <> show n) "" counted)
