module Main where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Console (log, logShow)

data Op = Push Int | Pop | AddTop | Skip Int | Count | Stop

type Machine = { counter :: Int, stack :: Array Int, steps :: Int, popped :: Int }

run :: Array Op -> Machine
run program = loop { counter: 0, stack: [], steps: 0, popped: 0 }
  where
  loop machine = case Array.index program machine.counter of
    Nothing -> machine
    Just Stop -> machine
    Just op -> loop (step op machine { counter = machine.counter + 1, steps = machine.steps + 1 })

step :: Op -> Machine -> Machine
step op machine = case op of
  Push value -> machine { stack = Array.snoc machine.stack value }
  Pop -> case Array.unsnoc machine.stack of
    Just { init } -> machine { stack = init, popped = machine.popped + 1 }
    Nothing -> machine
  AddTop -> case Array.unsnoc machine.stack of
    Just { init, last } -> addBelow last machine { stack = init }
    Nothing -> machine
  Skip offset ->
    if fromMaybe 0 (Array.last machine.stack) > 0 then machine { counter = machine.counter + offset }
    else machine
  Count -> machine { stack = Array.snoc machine.stack machine.steps }
  Stop -> machine

addBelow :: Int -> Machine -> Machine
addBelow top afterPop = case Array.unsnoc afterPop.stack of
  Just { init: rest, last: below } -> afterPop { stack = Array.snoc rest (below + top) }
  Nothing -> afterPop

main :: Effect Unit
main = do
  let finished = run [ Push 1, Push 2, AddTop, Skip 1, Pop, Count, Push 5, Pop, AddTop, AddTop, Stop, Push 9 ]
  logShow finished.stack
  logShow finished.counter
  logShow finished.steps
  logShow finished.popped
  let empty = run [ Pop, AddTop, Skip 3, Count ]
  log (show empty.stack <> " " <> show empty.counter <> " " <> show empty.popped)
