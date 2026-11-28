module Main where

import Prelude

import Data.Array.NonEmpty as NonEmptyArray
import Data.Semigroup.Traversable (traverse1)
import Data.String as String
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref as Ref

type Counter = { count :: Int, longest :: String, total :: Int }

newtype Forward a = Forward (Counter -> { state :: Counter, value :: a })

runForward :: forall a. Forward a -> Counter -> { state :: Counter, value :: a }
runForward (Forward run) = run

instance Functor Forward where
  map function (Forward run) = Forward \state -> do
    let ran = run state
    { state: ran.state, value: function ran.value }

instance Apply Forward where
  apply (Forward function) (Forward argument) = Forward \state -> do
    let earlier = function state
    let later = argument earlier.state
    { state: later.state, value: earlier.value later.value }

newtype Backward a = Backward (Counter -> { state :: Counter, value :: a })

runBackward :: forall a. Backward a -> Counter -> { state :: Counter, value :: a }
runBackward (Backward run) = run

instance Functor Backward where
  map function (Backward run) = Backward \state -> do
    let ran = run state
    { state: ran.state, value: function ran.value }

instance Apply Backward where
  apply (Backward function) (Backward argument) = Backward \state -> do
    let later = argument state
    let earlier = function later.state
    { state: earlier.state, value: earlier.value later.value }

counted :: String -> Counter -> { state :: Counter, value :: String }
counted label state = do
  let longest = if String.length label > String.length state.longest then label else state.longest
  { state: { count: state.count + 1, longest, total: state.total + String.length label }, value: label <> show state.count }

main :: Effect Unit
main = do
  zero <- Ref.read =<< Ref.new 0
  let count = 4000000 + zero
  let start = { count: zero, longest: "", total: zero }
  let labels = NonEmptyArray.snoc (NonEmptyArray.replicate count "x") "yy"
  let forward = runForward (traverse1 (Forward <<< counted) labels) start
  log (show forward.state <> " " <> show (NonEmptyArray.take 2 forward.value) <> " " <> show (NonEmptyArray.drop (count - 1) forward.value))
  let backward = runBackward (traverse1 (Backward <<< counted) labels) start
  log (show backward.state <> " " <> show (NonEmptyArray.take 2 backward.value) <> " " <> show (NonEmptyArray.drop (count - 1) backward.value))
  let few = runBackward (traverse1 (Backward <<< counted) (NonEmptyArray.cons' "a" [ "bb", "c" ])) start
  log (show few.state <> " " <> show few.value)
