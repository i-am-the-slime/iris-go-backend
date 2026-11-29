module Main where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (logShow)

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

main :: Effect Unit
main = do
  let built = build 4 { stack: [], before: [] }
  logShow built.stack
  logShow built.before
  let popped = popRemembering built
  logShow popped.stack
  logShow popped.before
  let shared = Array.cons 1 [ 2, 3 ]
  let left = Array.cons 10 shared
  let right = Array.cons 20 shared
  logShow [ left, right, shared ]
