module Main where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))

type History = { stack :: Array Int, before :: Array Int }

pushRemembering :: Int -> History -> History
pushRemembering value history = { stack: Array.cons value history.stack, before: history.stack }

popRemembering :: History -> History
popRemembering history = case Array.uncons history.stack of
  Just { tail } -> { stack: Array.cons 0 tail, before: history.stack }
  Nothing -> history

build :: Int -> History -> History
build n history
  | n <= 0 = history
  | otherwise = build (n - 1) (pushRemembering n history)

main :: Array String
main = [ show built.stack, show built.before, show popped.stack, show popped.before ]
  where
  built = build 4 { stack: [], before: [] }
  popped = popRemembering built
