module Main where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldr)
import Data.List (List(..), (:))
import Data.List as List
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)

type Item = { id :: Int, deps :: Array Int }

item :: Int -> Item
item i = { id: i, deps: if i < 2 then [] else [ i - 1, (i * 7) `mod` i, i / 2 ] }

topoSort :: Map Int (Tuple Boolean Item) -> List (Either Item Int) -> List Int
topoSort = go Nil
  where
  go acc index = case _ of
    Cons (Left done) rest -> go (Cons done.id acc) index rest
    Cons (Right key) rest
      | Just (Tuple false found) <- Map.lookup key index ->
          go acc (Map.insert key (Tuple true found) index) (foldr (Cons <<< Right) (Cons (Left found) rest) found.deps)
    Cons _ rest -> go acc index rest
    Nil -> List.reverse acc

reachable :: Map Int (Array Int) -> Int -> Set Int
reachable edges start = walk (Set.singleton start) (start : Nil)
  where
  walk seen = case _ of
    Nil -> seen
    node : rest ->
      let
        next = Array.filter (\n -> not (Set.member n seen)) (Map.lookup node edges # fromMaybe [])
      in
        walk (Array.foldl (flip Set.insert) seen next) (List.fromFoldable next <> rest)
  fromMaybe fallback = case _ of
    Just value -> value
    Nothing -> fallback

counted :: Map String Int -> List String -> Map String Int
counted totals = case _ of
  Nil -> totals
  word : rest -> counted (Map.alter (Just <<< maybe 1 (_ + 1)) word totals) rest
  where
  maybe fallback f = case _ of
    Just value -> f value
    Nothing -> fallback

found :: Map Int String -> List Int -> Int -> Int
found names keys count = case keys of
  Nil -> count
  key : rest -> found names rest (if Map.member key names then count + 1 else count)

data Instruction = Store Int | Load Int | Increment | Decrement | Double | Halve | Negate | Square | Remainder

-- One turn in nine writes the map: the loop reads the tree it is handed.
run :: Map Int Int -> Int -> List Instruction -> Int
run memory register = case _ of
  Nil -> register
  Store at : rest -> run (Map.insert at register memory) register rest
  Load at : rest -> run memory (register + (Map.lookup at memory # fromMaybe 0)) rest
  Increment : rest -> run memory (register + 1) rest
  Decrement : rest -> run memory (register - 1) rest
  Double : rest -> run memory (register * 2) rest
  Halve : rest -> run memory (register / 2) rest
  Negate : rest -> run memory (negate register) rest
  Square : rest -> run memory (register * register) rest
  Remainder : rest -> run memory (register `mod` 7) rest
  where
  fromMaybe fallback = case _ of
    Just value -> value
    Nothing -> fallback

main :: Effect Unit
main = do
  let items = map item (Array.range 0 12)
  let index = Map.fromFoldable (map (\it -> Tuple it.id (Tuple false it)) items)
  log (show (topoSort index (List.fromFoldable (map (\it -> Right it.id) items))))
  log (show (topoSort index (Right 9 : Right 4 : Nil)))
  log (show (map (\n -> List.length (topoSort index (Right n : Nil))) (Array.range 9 14)))
  log (show (map (\(Tuple key (Tuple visited _)) -> Tuple key visited) (Map.toUnfoldable index :: Array _)))
  let edges = Map.fromFoldable (map (\it -> Tuple it.id it.deps) items)
  log (show (Set.toUnfoldable (reachable edges 12) :: Array Int))
  log (show (Set.toUnfoldable (reachable edges 3) :: Array Int))
  let words = List.fromFoldable [ "b", "é", "a", "\x1F600", "b", "\xFB00", "a", "b", "" ]
  let base = Map.fromFoldable [ Tuple "a" 10, Tuple "z" 1 ]
  log (show (Map.toUnfoldable (counted base words) :: Array (Tuple String Int)))
  log (show (Map.toUnfoldable base :: Array (Tuple String Int)))
  log (show (Map.keys (counted Map.empty words)))
  let names = Map.fromFoldable [ Tuple 1 "one", Tuple 3 "three", Tuple 5 "five" ]
  log (show (found names (List.range 0 6) 0))
  let program = List.fromFoldable [ Increment, Double, Store 1, Square, Load 1, Store 2, Halve, Negate, Load 2, Remainder, Decrement, Load 9 ]
  let memory = Map.fromFoldable [ Tuple 9 100, Tuple 4 2 ]
  log (show (run memory 3 program))
  log (show (run memory 5 (Store 9 : Load 4 : Load 9 : Nil)))
  log (show (Map.toUnfoldable memory :: Array (Tuple Int Int)))
