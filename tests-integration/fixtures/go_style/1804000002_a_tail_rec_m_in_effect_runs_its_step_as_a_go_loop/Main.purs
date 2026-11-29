module Main where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRecM)
import Effect (Effect)
import Effect.Console (log)
import Effect.Ref as Ref

main :: Effect Unit
main = do
  log "-- an Effect loop that logs and counts in a Ref, its Done carrying the answer"
  visits <- Ref.new 0
  found <- tailRecM (searchLogging visits) 1
  seen <- Ref.read visits
  log ("found " <> show found <> " after " <> show seen <> " visits")
  log "-- several Loop sites, and binds nested inside the branches"
  total <- Ref.new 0
  steps <- tailRecM (walk total) { position: 0, direction: 1, turns: 0 }
  log ("walked " <> show steps.turns <> " turns to " <> show steps.position)
  Ref.read total >>= show >>> log
  log "-- ten million steps run in constant stack"
  counter <- Ref.new 0
  counted <- tailRecM (\index -> if index >= 10000000 then Done <$> Ref.read counter else Ref.modify_ (_ + 3) counter $> Loop (index + 1)) 0
  log (show counted)

searchLogging :: Ref.Ref Int -> Int -> Effect (Step Int Int)
searchLogging visits candidate = do
  Ref.modify_ (_ + 1) visits
  when (candidate `mod` 7 == 0) (log ("passing " <> show candidate))
  pure if candidate * candidate > 600 then Done candidate else Loop (candidate + 1)

type Walk = { position :: Int, direction :: Int, turns :: Int }

walk :: Ref.Ref Int -> Walk -> Effect (Step Walk Walk)
walk total state
  | state.turns >= 4 = pure (Done state)
  | state.position >= 5 = do
      Ref.modify_ (_ + state.position) total
      pure (Loop state { position = 4, direction = -1, turns = state.turns + 1 })
  | state.position <= -5 = do
      Ref.modify_ (_ - state.position) total
      log ("turning at " <> show state.position)
      pure (Loop state { position = -4, direction = 1, turns = state.turns + 1 })
  | otherwise = do
      seen <- Ref.modify (_ + 1) total
      if seen > 1000 then pure (Done state) else pure (Loop state { position = state.position + state.direction })
