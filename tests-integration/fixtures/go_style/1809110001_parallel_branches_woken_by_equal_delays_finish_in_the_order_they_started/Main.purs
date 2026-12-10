module Main where

import Prelude

import Control.Parallel (parallel, sequential)
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..), delay, forkAff, joinFiber, launchAff_)
import Effect.Class (liftEffect)
import Effect.Class.Console (log)
import Effect.Ref (Ref)
import Effect.Ref as Ref

-- | Timers that expire together fire in the order they were set, and each fiber they wake runs
-- | before the next: "foo" is appended before "bar", in every run.
main :: Effect Unit
main = launchAff_ do
  ref <- Ref.new "" # liftEffect
  both <- forkAff $ sequential $ { a: _, b: _ } <$> parallel (appendLater ref "foo") <*> parallel (appendLater ref "bar")
  delay (Milliseconds 15.0)
  appended <- Ref.read ref # liftEffect
  results <- joinFiber both
  log (appended <> " " <> results.a <> " " <> results.b)
  three <- sequential $ (\a b c -> a <> b <> c) <$> parallel (appendLater ref "1") <*> parallel (appendLater ref "2") <*> parallel (appendLater ref "3")
  appendedAgain <- Ref.read ref # liftEffect
  log (appendedAgain <> " " <> three)

appendLater :: Ref String -> String -> Aff String
appendLater ref s = do
  log ("start " <> s)
  delay (Milliseconds 10.0)
  Ref.modify_ (_ <> s) ref # liftEffect
  pure s
