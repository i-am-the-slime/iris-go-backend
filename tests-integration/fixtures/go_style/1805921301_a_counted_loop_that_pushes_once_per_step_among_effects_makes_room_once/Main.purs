module Main where

import Prelude

import Control.Monad.ST.Class (liftST)
import Data.Array as Array
import Data.Foldable (for_, sum)
import Data.Array.ST as STArray
import Effect (Effect, forE)
import Effect.Console (log)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Data.Tuple.Nested ((/\))

-- | Each element takes the next number from a shared counter, so the loop does more than push.
drawn :: Ref Int -> Int -> Int -> Effect (Array Int)
drawn counter low high = do
  items <- STArray.new # liftST
  forE low high \step -> do
    next <- Ref.modify (_ + 1) counter
    void (STArray.push (next * 10 + step) items # liftST)
  STArray.unsafeFreeze items # liftST

-- | Pushes onto an array that already holds elements.
drawnAfter :: Ref Int -> Array Int -> Int -> Effect (Array Int)
drawnAfter counter start count = do
  items <- STArray.thaw start # liftST
  forE 0 count \_ -> do
    next <- Ref.modify (_ * 2) counter
    void (STArray.push next items # liftST)
  STArray.unsafeFreeze items # liftST

-- | Every step pushes onto an array of its own, made inside the step.
freshEachStep :: Ref Int -> Int -> Effect Int
freshEachStep total count = do
  forE 0 count \step -> do
    own <- STArray.new # liftST
    void (STArray.push (step * 3) own # liftST)
    frozen <- STArray.unsafeFreeze own # liftST
    Ref.modify_ (_ + sum frozen) total
  Ref.read total

main :: Effect Unit
main = do
  counter <- Ref.new 0
  for_ [ 0 /\ 0, 3 /\ 1, -2 /\ 3, 5 /\ 9, 0 /\ 40 ] \(low /\ high) -> do
    items <- drawn counter low high
    log (show (Array.length items) <> " " <> show (sum items))
  doubling <- Ref.new 1
  after <- drawnAfter doubling [ 7, 8 ] 5
  log (show after)
  none <- drawnAfter doubling [ 9 ] (-4)
  log (show none)
  total <- Ref.new 0
  summed <- freshEachStep total 6
  log (show summed)
