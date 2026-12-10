module Main where

import Prelude

import Data.Maybe (Maybe)
import Effect (Effect)
import Effect.Aff (forkAff, launchAff_, supervise)
import Effect.Aff.AVar as AVar
import Effect.Class (liftEffect)
import Effect.Class.Console (log)
import Effect.Ref as Ref

-- | A putter blocked on a full AVar resumes when the supervised fiber's tryTake makes room: it is
-- | queued then, so it finishes before supervise kills the fibers still running at its end.
main :: Effect Unit
main = launchAff_ do
  trace <- Ref.new "" # liftEffect
  let note s = Ref.modify_ (_ <> s <> " ") trace # liftEffect
  var <- AVar.new 1
  supervise do
    _ <- forkAff do
      AVar.put 2 var
      note "child-resumed"
    taken :: Maybe Int <- AVar.tryTake var
    note ("parent-took-" <> show taken)
  left <- AVar.tryRead var
  note ("left-" <> show left)
  Ref.read trace # liftEffect >>= log
