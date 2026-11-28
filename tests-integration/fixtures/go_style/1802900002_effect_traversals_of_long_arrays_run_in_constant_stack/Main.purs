module Main where

import Prelude

import Data.Array as Array
import Data.String as String
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref as Ref

type Visit = { label :: String, order :: Int, longest :: String, total :: Int }

type Visits = { count :: Int, longest :: String, total :: Int }

newtype InOrder a = InOrder (Effect a)

runInOrder :: forall a. InOrder a -> Effect a
runInOrder (InOrder action) = action

instance Functor InOrder where
  map function (InOrder action) = InOrder (map function action)

instance Apply InOrder where
  apply (InOrder function) (InOrder argument) = InOrder do
    applied <- function
    value <- argument
    pure (applied value)

instance Applicative InOrder where
  pure value = InOrder (pure value)

newtype Reversed a = Reversed (Effect a)

runReversed :: forall a. Reversed a -> Effect a
runReversed (Reversed action) = action

instance Functor Reversed where
  map function (Reversed action) = Reversed (map function action)

instance Apply Reversed where
  apply (Reversed function) (Reversed argument) = Reversed do
    value <- argument
    applied <- function
    pure (applied value)

instance Applicative Reversed where
  pure value = Reversed (pure value)

visit :: Ref.Ref Visits -> String -> Effect Visit
visit visits label = do
  seen <- Ref.modify (\{ count, longest, total } -> { count: count + 1, longest: if String.length label > String.length longest then label else longest, total: total + String.length label }) visits
  pure { label, order: seen.count, longest: seen.longest, total: seen.total }

describe :: Array Visit -> String
describe visited = show (map _.order (Array.take 2 visited)) <> " " <> show (map _.order (Array.drop (Array.length visited - 2) visited)) <> " " <> show (map _.longest (Array.take 1 visited))

main :: Effect Unit
main = do
  zero <- Ref.read =<< Ref.new 0
  let labels = Array.replicate (4000000 + zero) "x" <> [ "yy" ]
  inOrder <- Ref.new { count: zero, longest: "", total: zero }
  visitedInOrder <- runInOrder (traverse (InOrder <<< visit inOrder) labels)
  log (describe visitedInOrder)
  log <<< show =<< Ref.read inOrder
  reversed <- Ref.new { count: zero, longest: "", total: zero }
  visitedReversed <- runReversed (traverse (Reversed <<< visit reversed) labels)
  log (describe visitedReversed)
  log <<< show =<< Ref.read reversed
  few <- Ref.new { count: zero, longest: "", total: zero }
  visitedFew <- runReversed (traverse (Reversed <<< visit few) [ "a", "bb", "c" ])
  log (show (map _.order visitedFew))
