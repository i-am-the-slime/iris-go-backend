module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (all, any, foldl, foldr, for_, length, sum)
import Data.List as List
import Data.Map (Map)
import Data.Map as Map
import Data.String (joinWith)
import Effect (Effect)
import Effect.Console (log)

type Todo = { title :: String, done :: Boolean, effort :: Int }

type Model = { todos :: Map Int Todo, next :: Int, frames :: Array String }

data Message = Add String Int | Toggle Int | Remove Int | Render

main :: Effect Unit
main = do
  let final = foldl update { todos: Map.empty, next: 0, frames: [] } messages
  for_ final.frames log
  log "-- the last frame, by effect"
  for_ (Map.values final.todos) \todo -> log (todo.title <> " " <> show todo.effort)
  where
  messages = Array.concat (Array.range 1 40 <#> \step -> [ Add ("task" <> show step) (step `mod` 7), Toggle (step `mod` 5) ] <> (if step `mod` 6 == 0 then [ Remove (step - 3), Render ] else []))

update :: Model -> Message -> Model
update model = case _ of
  Add title effort -> model { todos = Map.insert model.next { title, done: false, effort } model.todos, next = model.next + 1 }
  Toggle key -> model { todos = Map.update (\todo -> pure todo { done = not todo.done }) key model.todos }
  Remove key -> model { todos = Map.delete key model.todos }
  Render -> model { frames = Array.snoc model.frames (view model.todos) }

view :: Map Int Todo -> String
view todos = joinWith " | "
  [ joinWith "," (Map.values todos # Array.fromFoldable # Array.filter (not <<< _.done) <#> _.title)
  , "effort " <> show (sum (Map.values todos <#> _.effort))
  , "open " <> show (length (List.filter (not <<< _.done) (Map.values todos)) :: Int)
  , "first " <> foldr (\todo titles -> todo.title <> " " <> titles) "" (List.filter _.done (Map.values todos))
  , "heavy " <> show (Array.fromFoldable (List.filter (\todo -> todo.effort > 4) (Map.values todos)) <#> _.effort)
  , "reversed " <> show (Array.fromFoldable (List.reverse (Map.values todos <#> _.effort)))
  , "all " <> show (all _.done (Map.values todos)) <> " any " <> show (any _.done (Map.values todos))
  , "titles " <> foldl (\titles todo -> titles <> todo.title) "" (Map.values todos)
  ]
