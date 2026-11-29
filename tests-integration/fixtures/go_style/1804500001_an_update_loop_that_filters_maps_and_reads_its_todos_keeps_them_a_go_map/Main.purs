module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (all, any, foldl, foldr, length, sum)
import Data.FunctorWithIndex (mapWithIndex)
import Data.Map (Map)
import Data.Map as Map
import Effect (Effect)
import Effect.Console (log)

type Todo = { title :: String, done :: Boolean, effort :: Int }

type Model = { todos :: Map Int Todo, next :: Int, views :: Array String }

data Message
  = Add String Int
  | Toggle Int
  | Remove Int
  | ClearCompleted
  | Double
  | View

main :: Effect Unit
main = do
  log "-- every message folded into the model, viewed along the way"
  let final = foldl update initial messages
  Array.intercalate "\n" final.views # log
  log "-- the final todos"
  log (show (Array.fromFoldable (Map.values final.todos <#> _.title)))
  log (show (Array.fromFoldable (Map.keys final.todos) :: Array Int))
  log (show (Map.size final.todos) <> " " <> show (length final.todos :: Int))
  where
  messages =
    [ Add "milk" 1, Add "bread" 2, Add "eggs" 3, View, Toggle 1, Toggle 3, View, ClearCompleted
    , View, Add "jam" 5, Double, Toggle 2, View, Remove 4, Add "tea" 1, View, Toggle 2, Toggle 5
    , ClearCompleted, View
    ] <> Array.replicate 3 (Add "rice" 2) <> [ View ]

initial :: Model
initial = { todos: Map.empty, next: 0, views: [] }

update :: Model -> Message -> Model
update model = case _ of
  Add title effort ->
    model { todos = Map.insert model.next { title, done: false, effort } model.todos, next = model.next + 1 }
  Toggle key ->
    model { todos = Map.update (\todo -> pure todo { done = not todo.done }) key model.todos }
  Remove key ->
    model { todos = Map.delete key model.todos }
  ClearCompleted ->
    model { todos = Map.filter (not <<< _.done) model.todos }
  Double ->
    model { todos = model.todos <#> \todo -> todo { effort = todo.effort * 2 } }
  View ->
    model { views = Array.snoc model.views (view model.todos) }

view :: Map Int Todo -> String
view todos = Array.intercalate " | "
  [ show (Array.fromFoldable (Map.values todos <#> _.title))
  , show (Array.fromFoldable (Map.keys todos))
  , "open " <> show (Map.size (Map.filter (not <<< _.done) todos))
  , "effort " <> show (sum (Map.values todos <#> _.effort))
  , "left " <> show (foldl (\count todo -> if todo.done then count else count + 1) 0 todos)
  , "right " <> foldr (\todo titles -> todo.title <> "," <> titles) "" todos
  , "all done " <> show (all _.done todos)
  , "any done " <> show (any _.done todos)
  , "keyed " <> show (Map.keys (Map.filterWithKey (\key todo -> key > 1 && not todo.done) todos))
  , "labelled " <> show (Array.fromFoldable (Map.values (mapWithIndex (\key todo -> show key <> todo.title) todos)) :: Array String)
  ]
