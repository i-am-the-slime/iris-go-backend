module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Map as Map
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)

counts :: Array String -> Map.Map String Int
counts = Map.fromFoldableWith (+) <<< map (\word -> Tuple word 1)

labels :: Array Int -> String -> Map.Map Int String
labels keys tag = foldl (\m k -> Map.insert k (tag <> show k) m) Map.empty keys

shown :: forall v. Show v => Map.Map Int v -> String
shown = foldlWithIndex (\k text v -> text <> " " <> show k <> "=" <> show v) ""

main :: Effect Unit
main = do
  let added = Map.unionWith (+) (counts [ "a", "b", "a" ]) (counts [ "b", "c", "b" ])
  log (foldlWithIndex (\k text v -> text <> " " <> k <> "=" <> show v) "" added)
  let joined = Map.unionWith (\left right -> left <> "|" <> right) (labels [ 1, 3, 5 ] "l") (labels [ 3, 4, 5 ] "r")
  log (shown joined)
  log (shown (Map.union (labels [ 2, 4 ] "first") (labels [ 4, 6 ] "second")))
  let left = labels (Array.range 1 6) "x"
  let both = Map.union left (labels [ 0, 7 ] "y")
  log (shown both <> " /" <> shown left)
  log (show (Map.size (Map.unionWith (+) Map.empty (counts [ "q" ]))))
