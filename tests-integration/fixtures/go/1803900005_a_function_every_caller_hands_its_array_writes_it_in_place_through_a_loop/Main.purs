module Main where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)

type Machine = { counter :: Int, slots :: Array Int }

-- | Runs until the counter reaches the end; every step writes a slot of the only machine.
run :: Int -> Machine
run steps = go { counter: 0, slots: Array.replicate 4 0 }
  where
  go machine
    | machine.counter >= steps = machine
    | otherwise = go (store machine { counter = machine.counter + 1 })

store :: Machine -> Machine
store machine = case Array.index machine.slots (machine.counter `mod` 4) of
  Just slot -> machine { slots = fromMaybe machine.slots (Array.updateAt (machine.counter `mod` 4) (slot + machine.counter) machine.slots) }
  Nothing -> machine

main :: Array String
main = [ show (run 10).slots ]
