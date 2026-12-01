module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, foldr)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Console (log)

type Spot = { row :: Int, name :: String }

namesOf :: Int -> Array String
namesOf count = Array.mapWithIndex (\i _ -> "n" <> show ((i * 37) `mod` 101)) (Array.replicate count unit)

tallied :: Array String -> Map.Map String Int
tallied names = foldl (\m name -> Map.insertWith (+) name 1 m) Map.empty names

thinned :: Array String -> Map.Map String Int
thinned names = foldl (\m name -> if Array.length (Array.filter (_ == name) names) > 2 then Map.delete name m else m) (tallied names) (Array.take 40 names)

spots :: Int -> Map.Map Spot Int
spots count = foldl (\m i -> Map.alter (\seen -> Just (fromMaybe 0 seen + i)) { row: i `mod` 5 - 2, name: "s" <> show (i `mod` 7) } m) Map.empty (Array.range 0 count)

main :: Effect Unit
main = do
  let thin = thinned (namesOf 300)
  let spotted = spots 80
  log (show (Map.size thin) <> " " <> show (Map.findMin thin) <> " " <> show (Map.findMax thin))
  log (show (Map.lookupLT "n5" thin) <> " " <> show (Map.lookupGE "n50" thin))
  log (foldr (\n text -> show n <> text) "" thin)
  log (foldlWithIndex (\spot text n -> text <> " " <> show spot.row <> spot.name <> "=" <> show n) "" (Map.delete { row: 0, name: "s3" } spotted))
  log (show (Map.lookup { row: -2, name: "s0" } spotted) <> show (Map.member { row: 9, name: "s0" } spotted))
