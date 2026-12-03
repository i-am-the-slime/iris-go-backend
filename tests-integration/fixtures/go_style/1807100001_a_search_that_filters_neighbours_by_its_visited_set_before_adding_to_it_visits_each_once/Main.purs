module Main where

import Prelude

import Data.Array as Array
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set (Set)
import Data.Set as Set
import Data.Tuple.Nested ((/\))
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  let edges = Map.fromFoldable [ 0 /\ [ 1, 2 ], 1 /\ [ 2, 3 ], 2 /\ [ 0, 4 ], 3 /\ [ 4 ], 4 /\ [ 1, 5 ], 6 /\ [ 0 ] ]
  log ("visited from 0: " <> show (visitAll edges Set.empty [ 0 ] []))
  log ("visited from 6: " <> show (visitAll edges Set.empty [ 6 ] []))

visitAll :: Map Int (Array Int) -> Set Int -> Array Int -> Array Int -> Array Int
visitAll edges visited frontier order = case Array.uncons frontier of
  Nothing -> order
  Just { head, tail }
    | Set.member head visited -> visitAll edges visited tail order
    | otherwise -> do
        let fresh = Array.filter (\next -> not (Set.member next visited)) (fromMaybe [] (Map.lookup head edges))
        visitAll edges (Set.insert head visited) (tail <> fresh) (Array.snoc order head)
