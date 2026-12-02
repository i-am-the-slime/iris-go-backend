module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.String (joinWith)
import Data.String.CodeUnits as CodeUnits
import Effect (Effect)
import Effect.Console (log)

type Growing = { snapshots :: Array String, current :: String, steps :: Int }

-- Every step hands out the text so far and then keeps appending to it.
growing :: Array String -> Growing
growing = foldl step { snapshots: [], current: "start:", steps: 0 }
  where
  step state part
    | part == "reset" = state { current = "again:", steps = state.steps + 1 }
    | otherwise = state
        { snapshots = Array.snoc state.snapshots state.current
        , current = state.current <> part
        , steps = state.steps + 1
        }

-- A field is read into a record that outlives the step and then cleared and refilled with
-- text of the same length, which must not show through the text read before.
lastAndAll :: Array Char -> { all :: Array String, last :: String }
lastAndAll = foldl step { all: [], last: "", current: "" } >>> \state -> { all: state.all, last: state.last }
  where
  step state char
    | char == '.' = state { all = Array.snoc state.all state.current, last = state.current, current = "" }
    | otherwise = state { current = state.current <> CodeUnits.singleton char }

main :: Effect Unit
main = do
  let grown = growing [ "a", "b", "reset", "c", "d", "e" ]
  log (joinWith " / " grown.snapshots)
  log (grown.current <> " after " <> show grown.steps)
  let read = lastAndAll (CodeUnits.toCharArray "abc.xyz.123.")
  log (joinWith " " read.all <> " last " <> read.last)
