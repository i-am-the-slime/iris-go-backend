module Main where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)

data Instruction = Push Int | Add | Multiply | Duplicate | Swap | Drop

type Machine = { stack :: Array Int, steps :: Int }

run :: Array Instruction -> Machine
run program = continue { stack: [], steps: 0 } 0
  where
  continue machine counter = case Array.index program counter of
    Nothing -> machine
    Just instruction -> continue (execute instruction machine { steps = machine.steps + 1 }) (counter + 1)

execute :: Instruction -> Machine -> Machine
execute instruction machine = case instruction of
  Push value -> machine { stack = Array.cons value machine.stack }
  Add -> binary (+)
  Multiply -> binary (*)
  Duplicate -> case Array.head machine.stack of
    Just top -> machine { stack = Array.cons top machine.stack }
    Nothing -> machine
  Swap -> case Array.uncons machine.stack of
    Just { head: b, tail } -> case Array.uncons tail of
      Just { head: a, tail: rest } -> machine { stack = Array.cons a (Array.cons b rest) }
      Nothing -> machine
    Nothing -> machine
  Drop -> machine { stack = fromMaybe [] (Array.tail machine.stack) }
  where
  binary operation = case Array.uncons machine.stack of
    Just { head: b, tail } -> case Array.uncons tail of
      Just { head: a, tail: rest } -> machine { stack = Array.cons (operation a b) rest }
      Nothing -> machine
    Nothing -> machine

top :: Machine -> Int
top machine = fromMaybe (-1) (Array.index machine.stack 0)

second :: Machine -> Int
second machine = fromMaybe (-1) (Array.index machine.stack 1)

main :: Array String
main =
  [ show (top finished), show (second finished), show (Array.length finished.stack) ]
  where
  finished = run [ Push 2, Push 3, Add, Duplicate, Multiply, Push 7, Swap, Push 1, Push 9, Drop ]
