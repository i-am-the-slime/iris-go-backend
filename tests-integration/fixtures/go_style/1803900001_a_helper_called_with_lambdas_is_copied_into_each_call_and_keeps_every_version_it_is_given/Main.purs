module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Console (logShow)

type Machine = { stack :: Array Int, slots :: Array Int }

data Step = Push Int | Keep Int | Add | Drop

main :: Effect Unit
main = do
  let start = { stack: [], slots: Array.replicate 3 0 }
  let steps = [ Push 4, Push 5, Add, Keep 0, Push 7, Keep 1, Push 9, Drop, Push 2, Keep 2 ]
  let halfway = foldl step start (Array.take 6 steps)
  let finished = foldl step halfway (Array.drop 6 steps)
  let again = step (step halfway (Push 1)) (Keep 2)
  logShow halfway.slots
  logShow finished.slots
  logShow finished.stack
  logShow again.slots
  logShow halfway.slots
  logShow start.slots

step :: Machine -> Step -> Machine
step machine = case _ of
  Push value -> machine { stack = Array.cons value machine.stack }
  Keep slot -> pop \value rest -> rest { slots = fromMaybe rest.slots (Array.updateAt slot value rest.slots) }
  Add -> pop \b afterB -> case Array.uncons afterB.stack of
    Just { head: a, tail } -> afterB { stack = Array.cons (a + b) tail }
    Nothing -> afterB
  Drop -> pop \_ rest -> rest
  where
  pop continue = case Array.uncons machine.stack of
    Just { head, tail } -> continue head machine { stack = tail }
    Nothing -> machine
