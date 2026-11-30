module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)

main :: Effect Unit
main = do
  log "-- every step reads the model's todos, then writes the only version"
  let final = foldl stepAndView { model: initial, views: [] } (Array.range 1 40 <#> message)
  log (show final.views)
  log (show (Map.toUnfoldable final.model.todos :: Array _))
  log (show final.model.nextId <> " " <> show final.model.grown)

type Todo = { text :: String, done :: Boolean }

type Model = { todos :: Map Int Todo, nextId :: Int, grown :: Int }

data Msg = Add String | Toggle Int | Rename Int String | ClearDone | Noop

initial :: Model
initial = { todos: Map.empty, nextId: 0, grown: 0 }

message :: Int -> Msg
message n = case n `mod` 7 of
  0 -> Toggle (n `mod` 5)
  1 -> Add ("todo" <> show n)
  2 -> Rename (n `mod` 6) ("renamed" <> show n)
  3 -> Add ("more" <> show n)
  4 -> if n `mod` 3 == 0 then ClearDone else Toggle (n `mod` 4)
  5 -> Noop
  _ -> Add ("last" <> show n)

stepAndView :: { model :: Model, views :: Array String } -> Msg -> { model :: Model, views :: Array String }
stepAndView { model, views } msg = do
  let next = step model msg
  let viewed = if next.nextId `mod` 4 == 0 then Array.snoc views (view next) else views
  { model: next, views: viewed }

step :: Model -> Msg -> Model
step model msg = case msg of
  Toggle id -> model { todos = Map.update (\todo -> Just todo { done = not todo.done }) id model.todos }
  Add text -> do
    let todos = Map.insert model.nextId { text, done: false } model.todos
    model { todos = todos, nextId = model.nextId + 1, grown = model.grown + Map.size todos - Map.size model.todos }
  ClearDone -> model { todos = Map.filter (not <<< _.done) model.todos }
  Rename id text | Just todo <- Map.lookup id model.todos, not todo.done -> model { todos = Map.insert id todo { text = text } model.todos }
  Rename id text | Map.member id model.todos -> model { todos = Map.insert id { text: text <> "!", done: false } model.todos }
  _ -> model

view :: Model -> String
view model = do
  let open = Map.size (Map.filter (not <<< _.done) model.todos)
  let texts = Array.fromFoldable (Map.values model.todos) <#> _.text
  let first = Map.lookup 0 model.todos <#> _.text
  show (Map.size model.todos) <> "/" <> show open <> " " <> show texts <> " " <> show first
