module Main where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Traversable (for)
import Effect (Effect)
import Effect.Aff (Aff, forkAff, joinFiber, launchAff_)
import Effect.Aff.AVar as AVar
import Effect.Class (liftEffect)
import Effect.Class.Console (log)
import Effect.Ref as Ref

-- | Producers and consumers handing numbers through one AVar, with no timers: the order every
-- | step runs in follows from AVar's queues alone.
pipeline :: Int -> Int -> Int -> Aff String
pipeline producers consumers items = do
  trace <- liftEffect (Ref.new [])
  let note s = liftEffect (Ref.modify_ (_ <> [ s ]) trace)
  var <- AVar.empty
  ps <- for (Array.range 1 producers) \p -> forkAff do
    for_ (Array.range 1 items) \i -> do
      AVar.put (p * 100 + i) var
      note ("p" <> show p <> ":" <> show i)
  cs <- for (Array.range 1 consumers) \c -> forkAff do
    got <- for (Array.range 1 ((producers * items) / consumers)) \_ -> AVar.take var
    note ("c" <> show c <> " " <> show got)
    pure got
  for_ ps joinFiber
  results <- for cs joinFiber
  lines <- liftEffect (Ref.read trace)
  pure (show lines <> " " <> show results)

main :: Effect Unit
main = launchAff_ do
  for_ [ { p: 1, c: 1, n: 5 }, { p: 2, c: 1, n: 4 }, { p: 3, c: 3, n: 3 }, { p: 4, c: 2, n: 6 }, { p: 1, c: 4, n: 8 } ] \t ->
    pipeline t.p t.c t.n >>= log
