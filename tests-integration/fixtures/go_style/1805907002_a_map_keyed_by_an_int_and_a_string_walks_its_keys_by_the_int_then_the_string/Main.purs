module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)

type Tag = { shelf :: Int, label :: String }

tagged :: Int -> Int -> Array (Tuple Int String)
tagged shelves count =
  Array.mapWithIndex (\i _ -> Tuple (i `mod` shelves - 2) ("tag_" <> show (count - i))) (Array.replicate count unit)

counted :: Array (Tuple Int String) -> Map.Map (Tuple Int String) Int
counted = foldl (\m k -> Map.alter (\seen -> Just (fromMaybe 0 seen + 1)) k m) Map.empty

listed :: Map.Map (Tuple Int String) Int -> String
listed = foldlWithIndex (\(Tuple shelf label) text n -> text <> " " <> show shelf <> label <> "x" <> show n) ""

shelved :: Array Tag -> Map.Map Tag Int
shelved = foldl (\m tag -> Map.insertWith (+) tag 1 m) Map.empty

main :: Effect Unit
main = do
  log (listed (counted (tagged 3 12)))
  log (listed (counted (tagged 2 60 <> tagged 2 4)))
  log (listed (counted (tagged 40 45)))
  let tags = Array.mapWithIndex (\i _ -> { shelf: i `mod` 2, label: show (9 - i `mod` 10) }) (Array.replicate 50 unit)
  log (foldlWithIndex (\tag text n -> text <> " " <> tag.label <> "/" <> show tag.shelf <> "x" <> show n) "" (shelved tags))
