module Shapes.Vars where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.Set (Set)
import Data.Set as Set

data Shape
  = Var String
  | Con String
  | App Shape (Array Shape)
  | Arrow Shape Shape
  | Constrained (Array { args :: Array Shape }) Shape
  | Record (Array { value :: Shape }) (Maybe String)

-- The variables of a shape, each set folded into the next by `Set.union`, whose own definition
-- answers a function of the two sets.
variables :: Shape -> Set String
variables = case _ of
  Var name -> Set.singleton name
  Con _ -> Set.empty
  App head args -> Array.foldl (\acc arg -> Set.union acc (variables arg)) (variables head) args
  Arrow from to -> Set.union (variables from) (variables to)
  Constrained cs body ->
    let constrained = Array.foldl (\acc c -> Array.foldl (\names arg -> Set.union names (variables arg)) acc c.args) Set.empty cs
    in Set.union constrained (variables body)
  Record fields tail ->
    let found = Array.foldl (\acc field -> Set.union acc (variables field.value)) Set.empty fields
    in case tail of
      Just name -> Set.insert name found
      Nothing -> found
