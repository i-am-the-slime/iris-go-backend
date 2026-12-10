module Main where

import Prelude

import Data.Array as Array
import Data.List (List(..), (:))
import Data.List as List
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), maybe)
import Data.Tuple (Tuple(..), snd)
import Effect (Effect)
import Effect.Console (log)

data Step a = Emit a | Visit a

type SortState k v = { unvisited :: Map k (Tuple v (List k)), result :: List k }

-- graphs' topologicalSort: on every turn `go` hands the whole state to `visit`, which deletes what
-- it visits and hands the state back.
topologicalSort :: forall k v. Ord k => Map k (Tuple v (List k)) -> List k
topologicalSort graph = go initialState
  where
  go :: SortState k v -> List k
  go state@{ unvisited, result } = case Map.findMin unvisited of
    Just { key } -> go (visit state (Visit key : Nil))
    Nothing -> result

  visit :: SortState k v -> List (Step k) -> SortState k v
  visit state stack = case List.uncons stack of
    Nothing -> state
    Just { head: Emit k, tail: rest } ->
      let
        state' = { result: k : state.result, unvisited: state.unvisited }
      in
        visit state' rest
    Just { head: Visit k, tail: rest }
      | k `Map.member` state.unvisited ->
          let
            start = { result: state.result, unvisited: Map.delete k state.unvisited }
            next = maybe Nil snd (Map.lookup k graph)
          in
            visit start (map Visit next <> (Emit k : rest))
    Just { tail: rest } -> visit state rest

  initialState :: SortState k v
  initialState = { unvisited: graph, result: Nil }

graphOf :: Int -> Map Int (Tuple Int (List Int))
graphOf size = Map.fromFoldable (map vertex (Array.range 1 size))
  where
  vertex k = Tuple k (Tuple (k * 10) (if k * 2 <= size then (k * 2 : (if k * 3 <= size then k * 3 : Nil else Nil)) else Nil))

main :: Effect Unit
main = do
  log (show (topologicalSort (graphOf 12)))
  log (show (topologicalSort (graphOf 1)))
  log (show (topologicalSort (Map.empty :: Map Int (Tuple Int (List Int)))))
  let large = graphOf 3000
  log (show (List.length (topologicalSort large)) <> " " <> show (List.take 6 (topologicalSort large)))
  log (show (Map.size large))
