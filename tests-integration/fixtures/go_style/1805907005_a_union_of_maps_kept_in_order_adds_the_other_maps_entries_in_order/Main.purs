module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)

lowest :: Array Int -> Tuple Int (Map.Map Int Int)
lowest = foldl step (Tuple 0 Map.empty)
  where
  step (Tuple total m) k =
    let m' = Map.insert k (k * 10) m
    in case Map.findMin m' of
      Just { key } -> Tuple (total + key) m'
      Nothing -> Tuple total m'

main :: Effect Unit
main = do
  let Tuple total kept = lowest [ 5, 3, 9, 1, 7 ]
  let Tuple _ more = lowest [ 4, 3, 10 ]
  let merged = Map.unionWith (+) kept more
  log (show total <> foldlWithIndex (\k text v -> text <> " " <> show k <> "=" <> show v) "" merged)
  log (show (Map.findMax merged))
