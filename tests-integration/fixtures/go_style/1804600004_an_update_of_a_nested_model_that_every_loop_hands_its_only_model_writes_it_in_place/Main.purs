module Main where

import Prelude

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Foldable (foldM, foldl, for_)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Console (logShow)

type Model = { todos :: Map Int String, done :: Array Int, nextId :: Int, counts :: Array Int }

type State = { model :: Model, log :: Array String, steps :: Int }

data Msg = Add String | Remove Int | Finish Int | Bump Int | Rename Int String

update :: Msg -> Model -> Model
update msg model = case msg of
  Add text -> model { todos = Map.insert model.nextId text model.todos, nextId = model.nextId + 1 }
  Remove id -> model { todos = Map.delete id model.todos }
  Finish id -> case Map.lookup id model.todos of
    Just _ -> model { done = Array.snoc model.done id, todos = Map.delete id model.todos }
    Nothing -> model
  Bump i -> model { counts = fromMaybe model.counts (Array.modifyAt (i `mod` 8) (_ + 1) model.counts) }
  Rename id text -> model { todos = Map.update (\old -> if old == text then Nothing else Just (old <> text)) id model.todos }

describe :: Msg -> String
describe (Add text) = "add " <> text
describe (Remove id) = "remove " <> show id
describe (Finish id) = "finish " <> show id
describe (Bump id) = "bump " <> show id
describe (Rename id _) = "rename " <> show id

msgsFor :: Int -> Array Msg
msgsFor i = [ Add (show i), Add "x", Remove (i * 2), Finish (i + 1), Bump i, Rename (i - 1) "y" ]

initial :: State
initial = { model: { todos: Map.empty, done: [], nextId: 0, counts: Array.replicate 8 0 }, log: [], steps: 0 }

report :: State -> Effect Unit
report s = do
  logShow (Map.size s.model.todos)
  logShow s.model.nextId
  logShow (Array.length s.model.done)
  logShow s.model.counts
  logShow (Array.length s.log)
  logShow s.steps

loop :: Array Msg -> Int -> State -> State
loop msgs i acc = case Array.index msgs i of
  Nothing -> acc
  Just msg -> loop msgs (i + 1) acc { model = update msg acc.model, steps = acc.steps + 1 }

main :: Effect Unit
main = do
  let msgs = Array.concatMap msgsFor (Array.range 1 3000)
  effectful <- foldM (\acc msg -> pure acc { model = update msg acc.model, steps = acc.steps + 1 }) initial msgs
  report effectful
  report (loop msgs 0 initial)
  let st = ST.run do
        ref <- STRef.new initial
        for_ msgs \msg -> STRef.modify (\acc -> acc { model = update msg acc.model, log = Array.snoc acc.log (describe msg) }) ref
        STRef.read ref
  report st
  report initial
