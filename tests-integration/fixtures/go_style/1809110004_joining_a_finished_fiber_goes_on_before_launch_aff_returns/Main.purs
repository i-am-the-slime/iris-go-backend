module Main where

import Prelude

import Effect (Effect)
import Effect.Aff (forkAff, joinFiber, launchAff_)
import Effect.Class (liftEffect)
import Effect.Console (log)

-- | launchAff_ runs its fiber until the fiber waits for something that has not happened yet: a
-- | join of a fiber that already finished is not such a step, so "joined" comes before the code
-- | after launchAff_, and so does a forked child's join of a finished grandchild.
main :: Effect Unit
main = do
  launchAff_ do
    log "in aff" # liftEffect
    fiber <- forkAff (pure 1)
    value <- joinFiber fiber
    log ("joined " <> show value) # liftEffect
  log "after launchAff_"
  launchAff_ do
    child <- forkAff do
      log "child" # liftEffect
      value <- joinFiber =<< forkAff (pure 2)
      log "child joined" # liftEffect
      pure value
    log "parent" # liftEffect
    value <- joinFiber child
    log ("parent joined " <> show value) # liftEffect
  log "after the second launchAff_"
