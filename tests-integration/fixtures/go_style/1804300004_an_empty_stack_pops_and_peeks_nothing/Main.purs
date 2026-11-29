module Main where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Console (logShow)

type Stack = { items :: Array Int, misses :: Int }

pop :: Stack -> Stack
pop stack = case Array.uncons stack.items of
  Just { tail } -> stack { items = tail }
  Nothing -> stack { misses = stack.misses + 1 }

push :: Int -> Stack -> Stack
push value stack = stack { items = Array.cons value stack.items }

peek :: Stack -> Int
peek stack = fromMaybe (-1) (Array.head stack.items)

main :: Effect Unit
main = do
  let empty = { items: [], misses: 0 }
  let afterPops = pop (pop (pop (push 7 empty)))
  logShow afterPops.misses
  logShow (peek afterPops)
  logShow (Array.length afterPops.items)
  logShow (Array.null afterPops.items)
  logShow afterPops.items
  logShow (peek (push 3 afterPops))
