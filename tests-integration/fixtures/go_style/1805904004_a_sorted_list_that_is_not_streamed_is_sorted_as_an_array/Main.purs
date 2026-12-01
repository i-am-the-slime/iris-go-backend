module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Function (on)
import Data.List (List(..), (:))
import Data.List as List
import Data.List.NonEmpty as NEL
import Effect (Effect)
import Effect.Console (log)

build :: Int -> List Int -> List Int
build 0 acc = acc
build k acc = build (k - 1) (Cons (mod (k * 73 + 19) 199) acc)

type Item = { key :: Int, label :: String }

items :: List Item
items = map (\i -> { key: mod (i * 7) 5, label: "i" <> show i }) (List.range 1 12)

main :: Effect Unit
main = do
  let xs = build 300 Nil
  let groups = List.group (List.sort xs)
  log (show (List.length groups) <> " " <> show (foldl (\acc g -> mod (acc * 31 + NEL.head g * NEL.length g) 1000003) 0 groups))
  log (show (List.take 12 (List.sort xs)))
  log (show (List.sort (3 : 1 : 2 : Nil)))
  log (show (List.sort (Nil :: List Int)))
  log (show (List.sortBy (flip compare) (5 : 9 : 1 : 9 : 0 : -4 : Nil)))
  log (show (map _.label (List.sortBy (compare `on` _.key) items)))
  log (show (List.sort ("pear" : "apple" : "Zed" : "fig" : "apple" : Nil)))
  log (show (List.sort ('c' : 'a' : 'b' : Nil)))
  log (show (Array.fromFoldable (List.sort (List.range 100 (-100))) == Array.range (-100) 100))
