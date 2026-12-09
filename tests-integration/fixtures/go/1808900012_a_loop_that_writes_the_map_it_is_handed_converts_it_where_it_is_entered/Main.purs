module Main where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldr, sum)
import Data.List (List(..))
import Data.List as List
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))

type Item = { id :: Int, deps :: Array Int }

items :: Array Item
items = map (\i -> { id: i, deps: if i < 2 then [] else [ i - 1, i / 2 ] }) (Array.range 0 30)

index :: Map Int (Tuple Boolean Item)
index = Map.fromFoldable (map (\it -> Tuple it.id (Tuple false it)) items)

topoSort :: Map Int (Tuple Boolean Item) -> List (Either Item Int) -> List Int
topoSort = go Nil
  where
  go acc seen = case _ of
    Cons (Left done) rest -> go (Cons done.id acc) seen rest
    Cons (Right key) rest
      | Just (Tuple false found) <- Map.lookup key seen ->
          go acc (Map.insert key (Tuple true found) seen) (foldr (Cons <<< Right) (Cons (Left found) rest) found.deps)
    Cons _ rest -> go acc seen rest
    Nil -> List.reverse acc

main :: Array Int
main = do
  let sorted = topoSort index (List.fromFoldable (map (\it -> Right it.id) items))
  [ List.length sorted, sum (List.take 5 sorted), Map.size index ]
