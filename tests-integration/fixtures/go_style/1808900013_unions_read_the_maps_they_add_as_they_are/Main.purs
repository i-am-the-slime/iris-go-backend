module Main where

import Prelude

import Data.Array as Array
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)

names :: Array String
names = [ "z", "é", "a", "\x1F600", "\xFB00", "A", "ab", "" ]

small :: Int -> Map String Int
small i =
  Map.insert (nameAt (i * 3)) i (Map.singleton (nameAt (i + 1)) (i * 10))
  where
  nameAt n = names `Array.index` (n `mod` Array.length names) # fromMaybe ""

smalls :: Int -> Array (Map String Int)
smalls count = map (\i -> small i) (Array.range 0 count)

merged :: Array (Map String Int) -> Map String Int
merged maps = Array.foldl (\acc other -> Map.unionWith (\old new -> old * 3 + new) acc other) Map.empty maps

mergedIntoFresh :: Int -> Map Int Int
mergedIntoFresh count =
  Array.foldl (\acc i -> Map.unionWith (-) acc (Map.fromFoldable [ Tuple (i `mod` 5) i, Tuple (i `mod` 3) 1 ])) Map.empty (Array.range 1 count)

everyVersion :: Array (Map String Int) -> Array (Map String Int)
everyVersion maps = Array.scanl (\acc other -> Map.unionWith (+) acc other) Map.empty maps

sets :: Int -> Array (Set Int)
sets count = map (\i -> Set.fromFoldable [ i `mod` 11, (i * 7) `mod` 13 ]) (Array.range 0 count)

united :: Array (Set Int) -> Set Int
united = Array.foldl Set.union Set.empty

unitedNames :: Array (Map String Int) -> Set String
unitedNames maps = Array.foldl (\acc other -> Set.union acc (Map.keys other)) Set.empty maps

main :: Effect Unit
main = do
  let maps = smalls 20
  log (show (Map.toUnfoldable (merged maps) :: Array (Tuple String Int)))
  log (show (Map.keys (merged (smalls 3))))
  log (show (Map.toUnfoldable (merged []) :: Array (Tuple String Int)))
  log (show (Map.toUnfoldable (mergedIntoFresh 12) :: Array (Tuple Int Int)))
  log (show (map (\m -> Map.toUnfoldable m :: Array (Tuple String Int)) (everyVersion (smalls 3))))
  log (show (Set.toUnfoldable (united (sets 30)) :: Array Int))
  log (show (Set.toUnfoldable (unitedNames maps) :: Array String))
  log (show (Map.toUnfoldable (merged maps) == (Map.toUnfoldable (merged maps) :: Array (Tuple String Int))))
